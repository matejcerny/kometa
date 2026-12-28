package kometa.server

import kometa.domain.{
  Definition,
  DefinitionName,
  JarEntry,
  Kind,
  Location,
  Module,
  ModuleClasspath,
  ModuleId,
  ModuleName,
  ParseError,
  Platform,
  ScalaSources,
  SourceEntry,
  SourceLine,
  SourcesJar
}
import kometa.server.domain.{ DependenciesUnavailable, FetchFailed, Indexed, InspectInput as Input, Workspace }
import kometa.tasty.domain.{ CompiledFile, Inherited, Member, Modifier, OwnMembers, Owner }
import kometa.tasty.{ Lookup, Members, Printer }
import kyo.*
import kyo.McpHandler.{ ToolAnnotations, ToolOutcome }

/** Members and signatures of a class, trait, object, enum or type: from its `.tasty` or Scala 2.13 class file, else
  * from its sources.
  */
private[server] object Inspect:
  val inspectedKinds: Set[Kind] = Set(Kind.Class, Kind.Trait, Kind.Object, Kind.Enum, Kind.Type)
  private val privateModifier = "\\bprivate\\b".r
  private val missing = "Missing: inherited members and inferred types."
  private val unsupported = "Java and Scala 2.12 and older aren't supported."
  private val notReadReason = "no .tasty or Scala 2.13 class file"

  /** A searched workspace's index, and its modules' classpaths and sources as last saved until the build loads. */
  final case class Searched(indexed: Indexed, classpaths: Chunk[ModuleClasspath], sources: Chunk[ScalaSources])

  /** A definition and the modules that may have compiled it. */
  final private case class Candidate(definition: Definition, modules: Chunk[ModuleClasspath])

  /** What `candidate`'s compiled `file`, found in `root`, declares, as `module` compiles against it. */
  final private case class Compiled(
      module: ModuleClasspath,
      candidate: Candidate,
      root: Path,
      file: CompiledFile,
      own: OwnMembers
  )

  /** Each module's source entries, by its class folder; empty while none are loaded or saved. */
  private type SourcesByFolder = Map[Path, Chunk[SourceEntry]]

  /** The type `typeName` names, whole or only its members named `member`. */
  private enum Query:
    def typeName: String

    case WholeType(typeName: String)
    case OneMember(typeName: String, member: String)

  /** The types whose full name is one of some names, among those of the workspaces and of the sources jars beside some
    * roots.
    */
  private type Ancestors = (Set[String], Chunk[Path]) => Chunk[Definition] < (Async & Abort[DependenciesUnavailable])

  /** The one type `query` names, its candidates, and the definitions searched: every one named, then those in the
    * candidates' files.
    */
  final private case class Found(
      query: Query,
      fullName: String,
      candidates: Chunk[Candidate],
      definitions: Chunk[Definition]
  ):
    // A requested member may be private or compiler-generated, e.g. a case class's `copy`.
    def includeHidden: Boolean = query match
      case _: Query.WholeType => false
      case _: Query.OneMember => true

  /** An owner, and what it inherits or why that could not be read. */
  private type Listed = (Owner, Either[String, Chunk[Inherited]])

  /** An owner's definition in one source file, and the definitions nested directly in it there. */
  final private case class SourceOwner(
      definition: Definition,
      constructors: Chunk[Definition],
      members: Chunk[Definition]
  )

  /** Where the inspected classes are compiled: in workspaces' modules, or in a published artifact's jars. */
  private enum Origin:
    case Modules, Artifact

  /** Why an answer comes from sources. */
  private enum Fallback:
    case NotLoaded, NotCompiled, NotInJar
    case Unreadable(message: String)
    case NotFetched(message: String)

  def handler(
      workspaces: Workspaces,
      dependencies: DependencyIndex,
      fetcher: ArtifactFetcher,
      finder: ArtifactFinder
  )(using
      Frame
  ): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "inspect",
      description =
        "Show type signatures, inherited and companion members, or one member's, e.g. kyo.Chunk.map. Falls back " +
          "to source without compiled metadata.",
      annotations = ToolAnnotations(readOnlyHint = Present(true))
    ): input =>
      input.artifact match
        case Present(artifact) =>
          Progress.run(s"Fetching $artifact")(_ => inArtifact(artifact, fetcher, finder, dependencies, input))
        case Absent =>
          Kyo
            .foreach(input.workspaces)(nameOrPath => workspaces.find(nameOrPath).map(_.toRight(nameOrPath)))
            .map: found =>
              val (unknown, named) = found.partitionMap(identity)
              if unknown.nonEmpty then ToolOutcome.error(workspaces.unknown(unknown))
              else
                val covered = if named.isEmpty then workspaces.all else workspaces.all.filter(named.contains)
                Progress.run(s"Inspecting ${input.name}")(_ => search(covered, dependencies, input))

  /** Inspects only `artifact`: its sources jar's definitions, compiled in its jar against its dependencies' jars. */
  def inArtifact(
      artifact: String,
      fetcher: ArtifactFetcher,
      finder: ArtifactFinder,
      dependencies: DependencyIndex,
      input: Input
  )(using
      Frame
  ): ToolOutcome < Async =
    val combined = Chunk("module" -> input.module.nonEmpty, "workspaces" -> input.workspaces.nonEmpty)
      .collect { case (name, true) => name }
    // The compiled file readers take a module's classpath; this module is never shown.
    val module =
      Module(ModuleId(artifact), ModuleName(artifact), artifact, Platform.Jvm, isSbtBuild = false, isTest = false)
    ArtifactSources
      .pinned(artifact, combined, fetcher, finder)
      .map:
        case Left(problem)             => ToolOutcome.error(problem)
        case Right((jar, coordinates)) =>
          unavailable:
            dependencies
              .awaitNamed(jar, input.name)
              .map(named => lookedUp(named.map(Candidate(_, Chunk.empty)), notes = Chunk.empty, input))
              .map:
                case Left(outcome) => outcome
                case Right(named)  =>
                  inFiles(named, workspace = Chunk.empty, dependencies).map: found =>
                    val notFetched = (failed: FetchFailed) =>
                      fallback(found, Fallback.NotFetched(failed.message), notes = Chunk.empty, input)
                    Abort.recover[FetchFailed](notFetched)(
                      fetcher
                        .jars(coordinates)
                        .map: jars =>
                          val classpath = ModuleClasspath(module, classFolder = Path(), jars)
                          val held =
                            found.copy(candidates = found.candidates.map(_.copy(modules = Chunk(classpath))))
                          fromCompiled(
                            held,
                            Chunk(classpath),
                            sources = Map.empty,
                            Origin.Artifact,
                            (names, _) => dependencies.awaitTypes(jar, names),
                            notes = Chunk.empty,
                            input
                          )
                    )
  end inArtifact

  /** `outcome`, or the error when dependencies became unavailable while answering. */
  private def unavailable(outcome: ToolOutcome < (Async & Abort[DependenciesUnavailable]))(using
      Frame
  ): ToolOutcome < Async =
    Abort.recover[DependenciesUnavailable](problem => ToolOutcome.error(problem.message))(outcome)

  /** Inspects in `covered` and their sources jars, without waiting for jars still indexing. */
  def search(covered: Chunk[Workspace], dependencies: DependencyIndex, input: Input)(using
      Frame
  ): ToolOutcome < Async =
    for
      indexes <- Async.foreach(covered)(FindSymbol.index)
      classpaths <- Kyo.foreach(covered)(_.classpaths.get)
      sources <- Kyo.foreach(covered): workspace =>
        workspace.buildSources.get.map(_.fold(workspace.savedSources)(_.modules))
      // Workspaces may list the same jars.
      jars <- Kyo.foreach(covered)(_.sourcesJars.get).map(_.flatten.distinct)
      searched = indexes
        .zip(classpaths.zip(sources))
        .map:
          case (index, (moduleClasspaths, moduleSources)) => Searched(index, moduleClasspaths, moduleSources)
      outcome <- reply(searched, dependencies, jars, input)
    yield outcome

  /** Inspects in `searched` and `jars`, without waiting for jars still indexing. */
  def reply(searched: Chunk[Searched], dependencies: DependencyIndex, jars: Chunk[SourcesJar], input: Input)(using
      Frame
  ): ToolOutcome < Async =
    val skipped = searched.collect:
      case Searched(Indexed(name, _, Left(failed)), _, _) => s"Skipped $name: ${failed.message}"
    if skipped.nonEmpty && skipped.size == searched.size then ToolOutcome.error(skipped.mkString("\n"))
    else
      val modules = searched.flatMap(_.classpaths).filterNot(_.module.isSbtBuild).distinct
      val workspaceCandidates = searched.flatMap:
        case Searched(Indexed(_, root, Right(snapshot)), classpaths, _) =>
          snapshot.definitions.map: definition =>
            Candidate(definition.copy(location = FindSymbol.under(root, definition.location)), classpaths)
        case _ => Chunk.empty
      val workspace = workspaceCandidates.map(_.definition)
      val byModule = searched.flatMap(_.sources).map(listed => listed.module -> listed.entries).toMap
      val sources =
        modules.flatMap(classpath => byModule.get(classpath.module.id).map(classpath.classFolder -> _)).toMap
      val ancestors: Ancestors = (names, roots) =>
        val inWorkspace = workspace.filter(definition =>
          names.contains(definition.name.value) && inspectedKinds.contains(definition.kind)
        )
        dependencies
          .types(jars.filter(jar => roots.exists(Lookup.isBinary(jar.path, _))), names)
          .map(found => inWorkspace ++ found.definitions)
      unavailable:
        dependencies
          .namedAt(jars, input.name)
          .map: named =>
            def resolved(
                pool: Chunk[Candidate],
                notes: Chunk[String]
            ): ToolOutcome < (Async & Abort[DependenciesUnavailable]) =
              lookedUp(pool, notes, input) match
                case Left(outcome) => outcome
                case Right(found)  =>
                  val files = found.candidates.map(_.definition.location).distinct
                  Kyo
                    .foreach(jarEntries(files)): (jar, entries) =>
                      dependencies.definitionsAt(jar, named.stamps(jar), entries).map(jar -> _)
                    .map: read =>
                      val changed = read.collect { case (jar, Absent) => jar }
                      if changed.isEmpty then
                        val definitions = workspace.filter(definition => files.contains(definition.location)) ++
                          read.flatMap(_._2.toChunk).flatten
                        fromCompiled(
                          found.copy(definitions = definitions),
                          modules,
                          sources,
                          Origin.Modules,
                          ancestors,
                          notes,
                          input
                        )
                      else
                        val remaining = pool.filterNot(_.definition.location match
                          case file: Location.Dependency => changed.contains(sourceJar(file))
                          case _: Location.Workspace     => false)
                        resolved(
                          remaining,
                          notes ++ changed.map(jar => s"Skipped ${jar.path}: its index changed during inspect.")
                        )
                      end if
            resolved(
              workspaceCandidates ++ named.matches.definitions.map(Candidate(_, modules)),
              skipped ++ named.matches.notes
            )
    end if
  end reply

  /** The one type in `pool` that `input` names, else the error answer, followed by `notes`. */
  private def lookedUp(pool: Chunk[Candidate], notes: Chunk[String], input: Input): Either[ToolOutcome, Found] =
    val definitions = pool.map(_.definition)
    val types = definitions.filter(definition => inspectedKinds.contains(definition.kind))
    def typesNamed(name: String): Chunk[DefinitionName] = Lookup.named(types, name).map(_.name).distinct
    val (query, names) =
      val asType = typesNamed(input.name)
      val dot = input.name.lastIndexOf('.')
      if asType.nonEmpty || dot < 0 then (Query.WholeType(input.name), asType)
      else
        val owner = input.name.take(dot)
        val member = input.name.drop(dot + 1)
        (Query.OneMember(owner, member), if member.isEmpty then Chunk.empty else typesNamed(owner))
    if names.isEmpty then
      val missing = s"""No class, trait, object, enum or type, nor a member of one, is named "${input.name}"."""
      Left(ToolOutcome.error((missing +: notes).mkString("\n")))
    else if names.size > 1 then
      val listed = definitions
        .filter(definition => inspectedKinds.contains(definition.kind) && names.contains(definition.name))
        .distinctBy(definition => (definition.name, definition.kind, definition.location))
        .map: definition =>
          val shown = FindSymbol.place(definition.location, definition.line, copies = Chunk.empty)
          s"${FindSymbol.kindName(definition.kind)}  ${definition.name}  $shown"
      val header = s""""${query.typeName}" names several definitions; call inspect with a full name:"""
      Left(ToolOutcome.error(((header +: listed) ++ notes).mkString("\n")))
    else
      val fullName = names.head
      val candidates = pool
        .filter(candidate =>
          inspectedKinds.contains(candidate.definition.kind) && candidate.definition.name == fullName
        )
        .distinctBy(_.definition)
      Right(Found(query, fullName.value, candidates, definitions))
    end if
  end lookedUp

  /** `found` with the definitions in its candidates' files, `workspace`'s and those read from `dependencies`. */
  private def inFiles(found: Found, workspace: Chunk[Definition], dependencies: DependencyIndex)(using
      Frame
  ): Found < (Async & Abort[DependenciesUnavailable]) =
    val files = found.candidates.map(_.definition.location).distinct
    val inWorkspace = workspace.filter(definition => files.contains(definition.location))
    Kyo
      .foreach(jarEntries(files))((jar, entries) => dependencies.await(jar, entries))
      .map(read => found.copy(definitions = inWorkspace ++ read.flatten))

  private def sourceJar(file: Location.Dependency): SourcesJar = SourcesJar(file.jar, file.artifact, file.version)

  private def jarEntries(files: Chunk[Location]): Chunk[(SourcesJar, Set[JarEntry])] =
    val inJars = files.collect { case file: Location.Dependency => sourceJar(file) -> file.entry }
    inJars.map(_._1).distinct.map(jar => jar -> inJars.collect { case (`jar`, entry) => entry }.toSet)

  /** `found` read from its compiled file in `modules` with `sources` as `origin` says, else from sources, followed by
    * `notes`.
    */
  private def fromCompiled(
      found: Found,
      modules: Chunk[ModuleClasspath],
      sources: SourcesByFolder,
      origin: Origin,
      ancestors: Ancestors,
      notes: Chunk[String],
      input: Input
  )(using Frame): ToolOutcome < (Async & Abort[DependenciesUnavailable]) =
    val Found(query, fullName, candidates, definitions) = found
    val limit = if found.includeHidden then Int.MaxValue else input.limit
    ordered(modules, input.module) match
      case Left(problem) => ToolOutcome.error(problem)
      case Right(order)  =>
        recovered(compiled(order, candidates, fullName, found.includeHidden, sources)).map:
          case Left(message)    => fallback(found, Fallback.Unreadable(message), notes, input)
          case Right(maybeRead) =>
            val notRead = origin match
              case Origin.Artifact                                   => Fallback.NotInJar
              case Origin.Modules if candidates.head.modules.isEmpty => Fallback.NotLoaded
              case Origin.Modules                                    => Fallback.NotCompiled
            maybeRead.fold[ToolOutcome < (Async & Abort[DependenciesUnavailable])](
              fallback(found, notRead, notes, input)
            ): compiled =>
              val read = lined(compiled, fullName, definitions)
              def shown(name: String, owners: Chunk[Listed]): ToolOutcome < (Async & Abort[DependenciesUnavailable]) =
                parentLocations(owners.map(_._2), ancestors, sources).map: located =>
                  val lines = fromTasty(name, read, origin, owners, located)
                  ToolOutcome.ok(McpContent.Text((lines ++ notes).mkString("\n")))
              inherited(read, fullName, limit, found.includeHidden).map: groups =>
                val owners = read.own.owners.zip(groups)
                query match
                  case Query.WholeType(_)         => shown(fullName, owners)
                  case Query.OneMember(_, member) =>
                    val matched = matching(owners, member)
                    val kept = matched.filter((owner, inherited) =>
                      owner.members.nonEmpty || inherited.fold(_ => true, _.nonEmpty)
                    )
                    if matched.exists(hasMatch) then shown(s"$fullName.$member", kept)
                    else ToolOutcome.error((noMember(fullName, member, owners) ++ notes).mkString("\n"))
    end match
  end fromCompiled

  /** `found` with its own lines from the index, as Scala 2 class files record none. */
  private def lined(found: Compiled, fullName: String, definitions: Chunk[Definition]): Compiled = found.file match
    case _: CompiledFile.Tasty  => found
    case _: CompiledFile.Scala2 =>
      found.copy(own = MemberLines.fromSources(found.own, fullName, found.candidate.definition.location, definitions))

  /** `found` answered from sources for `reason`, followed by `notes`. */
  private def fallback(found: Found, reason: Fallback, notes: Chunk[String], input: Input): ToolOutcome =
    val owners = fromSources(found.fullName, found.candidates, found.definitions, found.includeHidden)
    val header = because(reason, found.candidates.head.definition.location, input.module)
    answerFromSources(found.query, found.fullName, owners, header, notes)

  /** Main JVM modules first; only the one named `module` when given and the build's classpaths are loaded. */
  def ordered(modules: Chunk[ModuleClasspath], module: Maybe[String]): Either[String, Chunk[ModuleClasspath]] =
    module match
      case Present(name) if modules.nonEmpty =>
        BuildTool
          .named(modules.map(_.module), ModuleName(name), platform = Absent)
          .map(named => modules.filter(classpath => named.contains(classpath.module)))
      case _ =>
        Right(modules.sortBy(classpath => classpath.module.platform != Platform.Jvm || classpath.module.isTest))

  /** The first module, in `order`, with a compiled file declaring `fullName` for one of `candidates`, paired with the
    * candidate in the file it was compiled from when there is one, preferring one in `sources` of the module whose
    * class folder holds the file; the module compiling that file instead when it's in `order`.
    */
  private def compiled(
      order: Chunk[ModuleClasspath],
      candidates: Chunk[Candidate],
      fullName: String,
      includeHidden: Boolean,
      sources: SourcesByFolder
  )(using Frame): Maybe[Compiled] < (Sync & Abort[FileSystemException | ParseError]) =
    Kyo.findFirst(order): module =>
      val held = candidates.filter(_.modules.contains(module))
      Kyo
        .findFirst(held)(
          read(order, module, _, fullName, includeHidden).map(
            _.filter(found => compiledFrom(found.candidate, found.own))
          )
        )
        .map:
          case Absent         => Kyo.findFirst(held)(read(order, module, _, fullName, includeHidden))
          case Present(found) =>
            // Scala 2 records only the source file's name, which other modules' files may share.
            val supplied = held.find(candidate =>
              compiledFrom(candidate, found.own) && inSources(candidate.definition.location, found.root, sources)
            )
            Present(supplied.fold(found)(candidate => found.copy(candidate = candidate)))

  /** What `candidate`'s first compiled file in `module` declaring `fullName` declares, from the module in `order` whose
    * class folder holds the file, else from `module`.
    */
  private def read(
      order: Chunk[ModuleClasspath],
      module: ModuleClasspath,
      candidate: Candidate,
      fullName: String,
      includeHidden: Boolean
  )(using Frame): Maybe[Compiled] < (Sync & Abort[FileSystemException | ParseError]) =
    Members
      .declaring(fullName, includeHidden)(Lookup.file(candidate.definition, module, _))
      .map:
        case Absent                => Absent
        case Present((found, own)) =>
          val compiling = order.find(_.classFolder == found.root).getOrElse(module)
          Maybe.when(own.owners.nonEmpty)(Compiled(compiling, candidate, found.root, found.file, own))

  private def compiledFrom(candidate: Candidate, own: OwnMembers): Boolean =
    sameFile(candidate.definition.location, own.sourcePath)

  /** Whether a workspace file is in `sources` of the module whose class folder is `root`. */
  private def inSources(location: Location, root: Path, sources: SourcesByFolder): Boolean = location match
    case Location.Workspace(path) => sources.get(root).exists(_.exists(_.contains(path)))
    case _: Location.Dependency   => false

  /** Whether a workspace file ends with `sourcePath`, relative to the source root; unknown paths and jars match. */
  private def sameFile(location: Location, sourcePath: Maybe[String]): Boolean = location match
    case Location.Workspace(path) =>
      sourcePath.forall(source => path.parts.endsWith(Chunk.from(source.split('/')).filter(_.nonEmpty)))
    case _: Location.Dependency => true

  /** Each owner's inherited members, or why they could not be read; `fullName` names them. */
  private def inherited(found: Compiled, fullName: String, limit: Int, includeHidden: Boolean)(using
      Frame
  ): Chunk[Either[String, Chunk[Inherited]]] < Sync =
    Kyo.foreach(found.own.owners)(owner =>
      recovered(Members.inherited(owner, fullName, found.module, limit, includeHidden))
    )

  private def recovered[A](read: A < (Sync & Abort[FileSystemException | ParseError]))(using
      Frame
  ): Either[String, A] < Sync =
    val failed: (FileSystemException | ParseError) => Either[String, A] =
      case error: ParseError          => Left(error.message)
      case error: FileSystemException => Left(error.getMessage)
    Abort.recover[FileSystemException | ParseError](failed)(read.map(Right(_)))

  /** `owners` with only their own and inherited members named `name`, their constructors left out. */
  private def matching(owners: Chunk[Listed], name: String): Chunk[Listed] =
    owners.map: (owner, inherited) =>
      val groups = inherited.map(_.flatMap:
        case from: Inherited.From =>
          Chunk(from.copy(members = from.members.filter(named(_, name)))).filter(_.members.nonEmpty)
        case notRead: Inherited.NotRead => Chunk(notRead))
      (owner.copy(constructors = Chunk.empty, members = owner.members.filter(named(_, name))), groups)

  private def named(member: Member, name: String): Boolean = Printer.simpleName(member.name) == name

  private def hasMatch(listed: Listed): Boolean =
    val (owner, inherited) = listed
    owner.members.nonEmpty || inherited.exists(_.exists:
      case _: Inherited.From    => true
      case _: Inherited.NotRead => false)

  /** That `owner` has no member `name`, its members' names close to it, and the ancestors that weren't read. */
  private def noMember(owner: String, name: String, owners: Chunk[Listed]): Chunk[String] =
    val groups = owners.flatMap((_, inherited) => inherited.getOrElse(Chunk.empty))
    val names = owners.flatMap((owner, _) => owner.members) ++ groups.flatMap:
      case Inherited.From(_, _, _, members, _) => members
      case Inherited.NotRead(_)                => Chunk.empty
    val notRead = groups.collect { case Inherited.NotRead(parent) => parent }.distinct
    val notReadLine =
      if notRead.isEmpty then Chunk.empty else Chunk(s"Not read, $notReadReason: ${notRead.mkString(", ")}")
    val failed = owners.flatMap((_, inherited) => inherited.left.toOption).distinct
    (s"""$owner has no member named "$name".${closeNames(
        name,
        names.map(member => Printer.simpleName(member.name))
      )}""" +: notReadLine) ++
      failed.map(message => s"Could not read inherited members: $message")

  /** A sentence naming `names` within a third of `name`'s length in edits, at least one, ignoring case. */
  private def closeNames(name: String, names: Chunk[String]): String =
    val allowed = (name.length / 3).max(1)
    val suggested = names.distinct
      .map(candidate => candidate -> distance(candidate.toLowerCase, name.toLowerCase))
      .filter((_, edits) => edits <= allowed)
      .sortBy((_, edits) => edits)
      .map((candidate, _) => candidate)
    if suggested.isEmpty then "" else s" Close names: ${suggested.mkString(", ")}."

  /** The fewest insertions, deletions and substitutions turning `from` into `to`. */
  private def distance(from: String, to: String): Int =
    val last = from.zipWithIndex.foldLeft(Vector.range(0, to.length + 1)):
      case (previous, (fromChar, row)) =>
        to.zipWithIndex.foldLeft(Vector(row + 1)):
          case (current, (toChar, column)) =>
            val substitution = previous(column) + (if fromChar == toChar then 0 else 1)
            current :+ substitution.min(previous(column + 1) + 1).min(current(column) + 1)
    last(to.length)

  /** Where each read ancestor's source is, by name and root, from `ancestors` and `sources`. */
  private def parentLocations(
      groups: Chunk[Either[String, Chunk[Inherited]]],
      ancestors: Ancestors,
      sources: SourcesByFolder
  )(using Frame): Map[(String, Path), String] < (Async & Abort[DependenciesUnavailable]) =
    val from = groups
      .flatMap(_.getOrElse(Chunk.empty))
      .collect:
        case Inherited.From(parent, root, sourcePath, _, _) => (parent, root, sourcePath)
    ancestors(from.map(_._1).toSet, from.map(_._2).distinct).map: indexed =>
      from
        .map: (parent, root, sourcePath) =>
          val binary = Lookup.jarName(root).filter(_.endsWith(".jar")).map(_.stripSuffix(".jar"))
          val matching = indexed
            .filter: definition =>
              definition.name.value == parent && (definition.location match
                case Location.Workspace(_)             => binary.isEmpty
                case Location.Dependency(jar, _, _, _) => Lookup.isBinary(jar, root))
            // The file it was compiled from, in its module's sources, then a class's or trait's line, not its companion's.
            .sortBy(definition =>
              (
                !sameFile(definition.location, sourcePath),
                !inSources(definition.location, root, sources),
                definition.kind == Kind.Object
              )
            )
          val shown = matching.headOption match
            case Some(definition) => FindSymbol.place(definition.location, definition.line, copies = Chunk.empty)
            case None             =>
              val file = sourcePath.getOrElse("unknown source")
              binary.fold(file)(jar => s"$jar.jar $file")
          (parent, root) -> shown
        .toMap
  end parentLocations

  private def fromTasty(
      name: String,
      found: Compiled,
      origin: Origin,
      owners: Chunk[Listed],
      located: Map[(String, Path), String]
  ): Chunk[String] =
    val format = found.file match
      case _: CompiledFile.Tasty  => ".tasty"
      case _: CompiledFile.Scala2 => "Scala 2.13 class file"
    val header = origin match
      case Origin.Modules  => s"$name from $format, module ${found.module.module.name}."
      case Origin.Artifact => s"$name from $format."
    val lines = owners
      .flatMap: (owner, inherited) =>
        val definition = found.candidate.definition
        val line = owner.definition.line.getOrElse(definition.line)
        val head =
          s"${shown(owner.definition)}  // ${FindSymbol.place(definition.location, line, copies = Chunk.empty)}"
        head +: (section("Constructors:", owner.constructors) ++ section("Members:", owner.members) ++
          inheritedLines(inherited, located))
    header +: lines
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
        if notRead.isEmpty then Chunk.empty else Chunk(s"  Not read, $notReadReason: ${notRead.mkString(", ")}")
      read ++ notReadLine

  private def section(title: String, members: Chunk[Member]): Chunk[String] =
    if members.isEmpty then Chunk.empty else s"  $title" +: members.map(memberLine)

  private def memberLine(member: Member): String =
    s"    ${shown(member)}${member.line.fold("")(line => s"  // line $line")}"

  private def shown(member: Member): String =
    val tag = if member.modifiers.contains(Modifier.Deprecated) then "@deprecated " else ""
    tag + Printer.member(member)

  /** `query` answered from `owners`, the source definitions of `fullName`, read for the reason `header` gives. */
  private def answerFromSources(
      query: Query,
      fullName: String,
      owners: Chunk[SourceOwner],
      header: String,
      notes: Chunk[String]
  ): ToolOutcome =
    def shown(name: String, kept: Chunk[SourceOwner]): ToolOutcome =
      val lines = s"$name from sources: $header" +: kept.flatMap(sourceLines)
      ToolOutcome.ok(McpContent.Text((lines ++ notes).mkString("\n")))
    query match
      case Query.WholeType(_)         => shown(fullName, owners)
      case Query.OneMember(_, member) =>
        val memberName = s"$fullName.$member"
        val matched = owners
          .map(owner =>
            owner.copy(constructors = Chunk.empty, members = owner.members.filter(_.name.value == memberName))
          )
          .filter(_.members.nonEmpty)
        if matched.nonEmpty then shown(memberName, matched)
        else
          val declared = owners.flatMap(_.members).map(_.name.value.stripPrefix(s"$fullName."))
          val lines = Chunk(
            s"""$fullName declares no member named "$member".${closeNames(member, declared)}""",
            s"Searched sources only: $header"
          )
          ToolOutcome.error((lines ++ notes).mkString("\n"))
    end match
  end answerFromSources

  /** Every workspace file defining `fullName`, as the index doesn't know their modules; else the first candidate's. */
  private def fromSources(
      fullName: String,
      candidates: Chunk[Candidate],
      definitions: Chunk[Definition],
      includeHidden: Boolean
  ): Chunk[SourceOwner] =
    val first = candidates.head.definition.location
    candidates
      .map(_.definition.location)
      .distinct
      .filter:
        case _: Location.Workspace => true
        case dependency            => dependency == first
      .flatMap(fileOwners(fullName, _, candidates, definitions, includeHidden))

  /** The definitions in `location` nested directly in `fullName`, each under the nearest owner above it: the class's
    * apart from its companion's; private ones only when `includeHidden`.
    */
  private def fileOwners(
      fullName: String,
      location: Location,
      candidates: Chunk[Candidate],
      definitions: Chunk[Definition],
      includeHidden: Boolean
  ): Chunk[SourceOwner] =
    val owners = candidates.map(_.definition).filter(_.location == location).sortBy(_.line.value)
    val prefix = s"$fullName."
    val children = definitions
      .filter: definition =>
        val name = definition.name.value
        definition.location == location && name.startsWith(prefix) && !name.drop(prefix.length).contains('.') &&
        (includeHidden || privateModifier.findFirstIn(definition.signature.value).isEmpty)
      .distinct
    val byOwner =
      children.groupBy(child => owners.filter(_.line.value <= child.line.value).lastOption.getOrElse(owners.head))
    owners.map: owner =>
      val (constructors, members) = byOwner.getOrElse(owner, Chunk.empty).partition(_.name.value == s"${prefix}this")
      SourceOwner(owner, constructors, members)
  end fileOwners

  private def sourceLines(owner: SourceOwner): Chunk[String] =
    val definition = owner.definition
    val place = FindSymbol.place(definition.location, definition.line, copies = Chunk.empty)
    s"${definition.signature.value}  // $place" +:
      (sourceSection("Constructors:", owner.constructors) ++ sourceSection("Members:", owner.members))

  private def sourceSection(title: String, definitions: Chunk[Definition]): Chunk[String] =
    if definitions.isEmpty then Chunk.empty
    else s"  $title" +: definitions.map(definition => s"    ${definition.signature.value}  // line ${definition.line}")

  /** The reason, what's missing, and how to get the full answer. */
  private def because(reason: Fallback, location: Location, module: Maybe[String]): String =
    val compileFirst = location match
      case Location.Workspace(path) =>
        s"compile the module holding $path, then call inspect again."
      case _: Location.Dependency => "call list-modules on its workspace, then inspect again."
    reason match
      case Fallback.NotLoaded   => s"the build's classpaths aren't loaded yet. $missing ${compileFirst.capitalize}"
      case Fallback.NotCompiled =>
        val where = module.fold("no module's classpath holds")(name => s"module $name's classpath doesn't hold")
        location match
          case _: Location.Workspace =>
            module.fold(s"$where its .tasty or class file yet. $missing ${compileFirst.capitalize}"): _ =>
              s"$where its .tasty or class file. $missing Retry without the module filter. If needed, $compileFirst"
          case _: Location.Dependency =>
            s"$where its .tasty or Scala 2.13 class file; $unsupported $missing There's no fuller answer."
      case Fallback.NotInJar =>
        s"its jar holds no .tasty or Scala 2.13 class file; $unsupported $missing There's no fuller answer."
      case Fallback.Unreadable(message) => s"its compiled file could not be read: $message. $missing"
      case Fallback.NotFetched(message) => s"its jars could not be fetched: $message. $missing"
  end because
end Inspect
