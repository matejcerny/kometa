package kometa.server

import kometa.domain.{ Definition, Kind, Location, ModuleClasspath, ModuleName, ParseError, Platform, SourceLine }
import kometa.server.domain.{ DependencyMatches, Indexed, InspectInput as Input, Workspace }
import kometa.tasty.domain.{ Inherited, Member, Modifier, OwnMembers }
import kometa.tasty.{ Lookup, Members, Printer }
import kyo.*
import kyo.McpHandler.{ ToolAnnotations, ToolOutcome }

/** Members and signatures of a class, trait, object, enum or type: from its `.tasty` file, else from its sources. */
private[server] object Inspect:
  private val inspectedKinds: Set[Kind] = Set(Kind.Class, Kind.Trait, Kind.Object, Kind.Enum, Kind.Type)
  private val privateModifier = "\\bprivate\\b".r
  private val missing = "Missing: inherited members and inferred types."

  /** A searched workspace's index, and its modules' classpaths as last saved. */
  final case class Searched(indexed: Indexed, classpaths: Chunk[ModuleClasspath])

  /** A definition and the modules that may have compiled it. */
  final private case class Candidate(definition: Definition, modules: Chunk[ModuleClasspath])

  /** What `candidate`'s `.tasty` file declares, as `module` compiles against it. */
  final private case class Compiled(module: ModuleClasspath, candidate: Candidate, own: OwnMembers)

  /** Why an answer comes from sources. */
  private enum Fallback:
    case NotLoaded, NotCompiled
    case Unreadable(message: String)

  def handler(workspaces: Workspaces, dependencies: DependencyIndex)(using
      Frame
  ): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "inspect",
      description =
        s"Shows what a class, trait, object, enum or type declares and inherits, with signatures and lines: constructors, every overload, the companion's members, an opaque type's extensions. Reads the .tasty files of the last compile; without them, lists the definitions in its sources and says what's missing.\n${workspaces.listing}",
      annotations = ToolAnnotations(readOnlyHint = Present(true))
    ): input =>
      Kyo
        .foreach(input.workspaces)(nameOrPath => workspaces.find(nameOrPath).map(_.toRight(nameOrPath)))
        .map: found =>
          val (unknown, named) = found.partitionMap(identity)
          if unknown.nonEmpty then ToolOutcome.error(workspaces.unknown(unknown))
          else
            val covered = if named.isEmpty then workspaces.all else workspaces.all.filter(named.contains)
            Progress.run(s"Inspecting ${input.name}")(_ => search(covered, dependencies, input))

  /** Inspects in `covered` and their sources jars, without waiting for jars still indexing. */
  def search(covered: Chunk[Workspace], dependencies: DependencyIndex, input: Input)(using
      Frame
  ): ToolOutcome < Async =
    for
      indexes <- Async.foreach(covered)(FindSymbol.index)
      classpaths <- Kyo.foreach(covered)(_.classpaths.get)
      // Workspaces may list the same jars.
      jars <- Kyo.foreach(covered)(_.sourcesJars.get).map(_.flatten.distinct)
      indexed <- dependencies.indexed(jars)
      outcome <- reply(indexes.zip(classpaths).map(Searched(_, _)), indexed, input)
    yield outcome

  def reply(searched: Chunk[Searched], dependencies: DependencyMatches, input: Input)(using
      Frame
  ): ToolOutcome < Sync =
    val skipped = searched.collect:
      case Searched(Indexed(name, _, Left(failed)), _) => s"Skipped $name: ${failed.message}"
    val notes = skipped ++ pendingLine(dependencies.pending)
    val modules = searched.flatMap(_.classpaths).filterNot(_.module.isSbtBuild).distinct
    val workspaceCandidates = searched.flatMap:
      case Searched(Indexed(_, root, Right(snapshot)), classpaths) =>
        snapshot.definitions.map: definition =>
          Candidate(definition.copy(location = FindSymbol.under(root, definition.location)), classpaths)
      case _ => Chunk.empty
    val pool = workspaceCandidates ++ dependencies.definitions.map(Candidate(_, modules))
    val definitions = pool.map(_.definition)
    val names = Lookup
      .named(definitions.filter(definition => inspectedKinds.contains(definition.kind)), input.name)
      .map(_.name)
      .distinct
    if skipped.nonEmpty && skipped.size == searched.size then ToolOutcome.error(skipped.mkString("\n"))
    else if names.isEmpty then
      ToolOutcome.error(
        (s"""No class, trait, object, enum or type is named "${input.name}".""" +: notes).mkString("\n")
      )
    else if names.size > 1 then
      val listed = definitions
        .filter(definition => inspectedKinds.contains(definition.kind) && names.contains(definition.name))
        .distinctBy(definition => (definition.name, definition.kind, definition.location))
        .map: definition =>
          val shown = FindSymbol.place(definition.location, definition.line, copies = Chunk.empty)
          s"${FindSymbol.kindName(definition.kind)}  ${definition.name}  $shown"
      val header = s""""${input.name}" names several definitions; call inspect with a full name:"""
      ToolOutcome.error(((header +: listed) ++ notes).mkString("\n"))
    else
      val fullName = names.head
      val candidates = pool
        .filter(candidate =>
          inspectedKinds.contains(candidate.definition.kind) && candidate.definition.name == fullName
        )
        .distinctBy(_.definition)
      ordered(modules, input.module) match
        case Left(problem) => ToolOutcome.error(problem)
        case Right(order)  =>
          def fallback(reason: Fallback): ToolOutcome =
            val lines = fromSources(fullName.value, candidates, definitions, reason, input.module)
            ToolOutcome.ok(McpContent.Text((lines ++ notes).mkString("\n")))
          recovered(compiled(order, candidates, fullName.value)).map:
            case Left(message)    => fallback(Fallback.Unreadable(message))
            case Right(maybeRead) =>
              maybeRead.fold[ToolOutcome < Sync](
                fallback(if candidates.head.modules.isEmpty then Fallback.NotLoaded else Fallback.NotCompiled)
              ): found =>
                inherited(found, fullName.value, input.limit).map: groups =>
                  val located = parentLocations(groups, definitions)
                  val lines = fromTasty(fullName.value, found, groups, located)
                  ToolOutcome.ok(McpContent.Text((lines ++ notes).mkString("\n")))
      end match
    end if
  end reply

  /** Main JVM modules first; only the one named `module` when given and the build's classpaths are loaded. */
  private def ordered(modules: Chunk[ModuleClasspath], module: Maybe[String]): Either[String, Chunk[ModuleClasspath]] =
    module match
      case Present(name) if modules.nonEmpty =>
        BuildTool
          .named(modules.map(_.module), ModuleName(name), platform = Absent)
          .map(named => modules.filter(classpath => named.contains(classpath.module)))
      case _ =>
        Right(modules.sortBy(classpath => classpath.module.platform != Platform.Jvm || classpath.module.isTest))

  /** The first module, in `order`, with a `.tasty` file declaring `fullName` for one of `candidates`, paired with the
    * candidate in the file it was compiled from when there is one.
    */
  private def compiled(order: Chunk[ModuleClasspath], candidates: Chunk[Candidate], fullName: String)(using
      Frame
  ): Maybe[Compiled] < (Sync & Abort[FileSystemException | ParseError]) =
    Kyo.findFirst(order): module =>
      val held = candidates.filter(_.modules.contains(module))
      Kyo
        .findFirst(held)(read(module, _, fullName).map(_.filter(found => compiledFrom(found.candidate, found.own))))
        .map:
          case Absent  => Kyo.findFirst(held)(read(module, _, fullName))
          case matched => matched

  /** What `candidate`'s `.tasty` file in `module` declares, when it declares `fullName`. */
  private def read(module: ModuleClasspath, candidate: Candidate, fullName: String)(using
      Frame
  ): Maybe[Compiled] < (Sync & Abort[FileSystemException | ParseError]) =
    Lookup
      .file(candidate.definition, module)
      .map:
        case Absent         => Absent
        case Present(found) =>
          Abort
            .get(Members.own(found.file, fullName))
            .map(own => Maybe.when(own.owners.nonEmpty)(Compiled(module, candidate, own)))

  private def compiledFrom(candidate: Candidate, own: OwnMembers): Boolean =
    sameFile(candidate.definition.location, own.sourcePath)

  /** Whether a workspace file ends with `sourcePath`, relative to the source root; unknown paths and jars match. */
  private def sameFile(location: Location, sourcePath: Maybe[String]): Boolean = location match
    case Location.Workspace(path) =>
      sourcePath.forall(source => path.parts.endsWith(Chunk.from(source.split('/')).filter(_.nonEmpty)))
    case _: Location.Dependency => true

  /** Each owner's inherited members, or why they could not be read; `fullName` names them. */
  private def inherited(found: Compiled, fullName: String, limit: Int)(using
      Frame
  ): Chunk[Either[String, Chunk[Inherited]]] < Sync =
    Kyo.foreach(found.own.owners)(owner => recovered(Members.inherited(owner, fullName, found.module, limit)))

  private def recovered[A](read: A < (Sync & Abort[FileSystemException | ParseError]))(using
      Frame
  ): Either[String, A] < Sync =
    val failed: (FileSystemException | ParseError) => Either[String, A] =
      case error: ParseError          => Left(error.message)
      case error: FileSystemException => Left(error.getMessage)
    Abort.recover[FileSystemException | ParseError](failed)(read.map(Right(_)))

  /** Where each read ancestor's source is, by name and root, from the index. */
  private def parentLocations(
      groups: Chunk[Either[String, Chunk[Inherited]]],
      definitions: Chunk[Definition]
  ): Map[(String, Path), String] =
    val from = groups
      .flatMap(_.getOrElse(Chunk.empty))
      .collect:
        case Inherited.From(parent, root, sourcePath, _, _) => (parent, root, sourcePath)
    val names = from.map(_._1).toSet
    val indexed = definitions.filter(definition =>
      names.contains(definition.name.value) && inspectedKinds.contains(definition.kind)
    )
    from
      .map: (parent, root, sourcePath) =>
        val binary = Lookup.jarName(root).filter(_.endsWith(".jar")).map(_.stripSuffix(".jar"))
        val matching = indexed
          .filter: definition =>
            definition.name.value == parent && (definition.location match
              case Location.Workspace(_)             => binary.isEmpty
              case Location.Dependency(jar, _, _, _) =>
                binary.nonEmpty && jar.name.map(_.stripSuffix("-sources.jar")) == binary)
          // The file it was compiled from, then a class's or trait's line, not its companion's.
          .sortBy(definition => (!sameFile(definition.location, sourcePath), definition.kind == Kind.Object))
        val shown = matching.headOption match
          case Some(definition) => FindSymbol.place(definition.location, definition.line, copies = Chunk.empty)
          case None             =>
            val file = sourcePath.getOrElse("unknown source")
            binary.fold(file)(jar => s"$jar.jar $file")
        (parent, root) -> shown
      .toMap
  end parentLocations

  private def fromTasty(
      fullName: String,
      found: Compiled,
      groups: Chunk[Either[String, Chunk[Inherited]]],
      located: Map[(String, Path), String]
  ): Chunk[String] =
    val header = s"$fullName from .tasty, module ${found.module.module.name}."
    val owners = found.own.owners
      .zip(groups)
      .flatMap: (owner, inherited) =>
        val definition = found.candidate.definition
        val line = owner.definition.line.getOrElse(definition.line)
        val head =
          s"${shown(owner.definition)}  // ${FindSymbol.place(definition.location, line, copies = Chunk.empty)}"
        head +: (section("Constructors:", owner.constructors) ++ section("Members:", owner.members) ++
          inheritedLines(inherited, located))
    header +: owners
  end fromTasty

  private def inheritedLines(
      inherited: Either[String, Chunk[Inherited]],
      located: Map[(String, Path), String]
  ): Chunk[String] = inherited match
    case Left(message) => Chunk(s"  Could not read inherited members: $message")
    case Right(groups) =>
      val read = groups.flatMap:
        case Inherited.From(parent, root, _, members, hidden) =>
          val cut = if hidden > 0 then Chunk(s"    … $hidden more, raise limit") else Chunk.empty
          s"  Inherited from $parent  // ${located((parent, root))}" +: (members.map(memberLine) ++ cut)
        case Inherited.NotRead(_) => Chunk.empty
      val notRead = groups.collect { case Inherited.NotRead(parent) => parent }
      val notReadLine =
        if notRead.isEmpty then Chunk.empty else Chunk(s"  Not read, no .tasty file: ${notRead.mkString(", ")}")
      read ++ notReadLine

  private def section(title: String, members: Chunk[Member]): Chunk[String] =
    if members.isEmpty then Chunk.empty else s"  $title" +: members.map(memberLine)

  private def memberLine(member: Member): String =
    s"    ${shown(member)}${member.line.fold("")(line => s"  // line $line")}"

  private def shown(member: Member): String =
    val tag = if member.modifiers.contains(Modifier.Deprecated) then "@deprecated " else ""
    tag + Printer.member(member)

  /** Every workspace file defining `fullName`, as the index doesn't know their modules; else the first candidate's. */
  private def fromSources(
      fullName: String,
      candidates: Chunk[Candidate],
      definitions: Chunk[Definition],
      reason: Fallback,
      module: Maybe[String]
  ): Chunk[String] =
    val first = candidates.head.definition.location
    val locations = candidates
      .map(_.definition.location)
      .distinct
      .filter:
        case _: Location.Workspace => true
        case dependency            => dependency == first
    val ownerLines = locations.flatMap(fileLines(fullName, _, candidates, definitions))
    s"$fullName from sources: ${because(reason, first, module)}" +: ownerLines
  end fromSources

  /** The definitions in `location` nested directly in `fullName`, each under the nearest owner above it: the class's
    * apart from its companion's.
    */
  private def fileLines(
      fullName: String,
      location: Location,
      candidates: Chunk[Candidate],
      definitions: Chunk[Definition]
  ): Chunk[String] =
    val owners = candidates.map(_.definition).filter(_.location == location).sortBy(_.line.value)
    val prefix = s"$fullName."
    val children = definitions
      .filter: definition =>
        val name = definition.name.value
        definition.location == location && name.startsWith(prefix) && !name.drop(prefix.length).contains('.') &&
        privateModifier.findFirstIn(definition.signature.value).isEmpty
      .distinct
    val byOwner =
      children.groupBy(child => owners.filter(_.line.value <= child.line.value).lastOption.getOrElse(owners.head))
    owners.flatMap: owner =>
      val (constructors, members) = byOwner.getOrElse(owner, Chunk.empty).partition(_.name.value == s"${prefix}this")
      val head = s"${owner.signature.value}  // ${FindSymbol.place(location, owner.line, copies = Chunk.empty)}"
      head +: (sourceSection("Constructors:", constructors) ++ sourceSection("Members:", members))
  end fileLines

  private def sourceSection(title: String, definitions: Chunk[Definition]): Chunk[String] =
    if definitions.isEmpty then Chunk.empty
    else s"  $title" +: definitions.map(definition => s"    ${definition.signature.value}  // line ${definition.line}")

  /** The reason, what's missing, and how to get the full answer. */
  private def because(reason: Fallback, location: Location, module: Maybe[String]): String =
    val compileFirst = location match
      case Location.Workspace(path) =>
        module.fold(s"Compile the module holding $path")(name => s"Compile module $name") + ", then call inspect again."
      case _: Location.Dependency => "Call list-modules on its workspace, then inspect again."
    reason match
      case Fallback.NotLoaded   => s"the build's classpaths aren't loaded yet. $missing $compileFirst"
      case Fallback.NotCompiled =>
        val where = module.fold("no module's classpath holds")(name => s"module $name's classpath doesn't hold")
        location match
          case _: Location.Workspace  => s"$where its .tasty file yet. $missing $compileFirst"
          case _: Location.Dependency =>
            s"$where its .tasty file, as Java and Scala 2 jars have none. $missing There's no fuller answer."
      case Fallback.Unreadable(message) => s"its .tasty file could not be read: $message. $missing"

  private def pendingLine(pendingJars: Int): Chunk[String] =
    if pendingJars == 0 then Chunk.empty
    else Chunk(s"$pendingJars ${if pendingJars == 1 then "jar" else "jars"} still indexing.")
end Inspect
