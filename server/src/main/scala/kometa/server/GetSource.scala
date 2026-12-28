package kometa.server

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.util.zip.ZipFile
import kometa.domain.{ Definition, FailedFile, LineRange, Location, ModuleClasspath, SourceLine }
import kometa.server.domain.{ DependencyMatches, GetSourceInput as Input, Indexed, Workspace }
import kometa.tasty.Lookup
import kyo.*
import kyo.McpHandler.{ ToolAnnotations, ToolOutcome }
import scala.annotation.tailrec
import scala.util.Using

/** A definition's source lines, from its workspace file or sources jar. */
private[server] object GetSource:
  private val listedNames = 20

  /** Definitions to show, and the other jars holding copies of them. */
  final private case class Chosen(definitions: Chunk[Definition], copies: Chunk[Location.Dependency])

  def handler(
      workspaces: Workspaces,
      dependencies: DependencyIndex,
      fetcher: ArtifactFetcher,
      finder: ArtifactFinder
  )(using
      Frame
  ): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "get-source",
      description = "Show a definition's source by name, e.g. kyo.Chunk.map.",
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
                Progress.run(s"Reading ${input.name}")(_ => search(covered, dependencies, input))

  /** Reads only from `artifact`'s sources jar, waiting for its index. */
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
    ArtifactSources
      .named(artifact, combined, fetcher, finder, dependencies, input.name)
      .map:
        case Left(problem)      => ToolOutcome.error(problem)
        case Right(definitions) =>
          val found = DependencyMatches.Found(definitions, pending = 0)
          reply(indexes = Chunk.empty, classpaths = Chunk.empty, found, input)
  end inArtifact

  /** Reads from `covered` and their sources jars, without waiting for jars still indexing. */
  def search(covered: Chunk[Workspace], dependencies: DependencyIndex, input: Input)(using
      Frame
  ): ToolOutcome < Async =
    for
      indexes <- Async.foreach(covered)(FindSymbol.index)
      classpaths <- Kyo.foreach(covered)(_.classpaths.get).map(_.flatten)
      // Workspaces may list the same jars.
      jars <- Kyo.foreach(covered)(_.sourcesJars.get).map(_.flatten.distinct)
      named <- dependencies.named(jars, input.name)
      outcome <- reply(indexes, classpaths, named, input)
    yield outcome

  def reply(
      indexes: Chunk[Indexed],
      classpaths: Chunk[ModuleClasspath],
      dependencies: DependencyMatches,
      input: Input
  )(using Frame): ToolOutcome < Sync =
    val skipped = indexes.collect { case Indexed(name, _, Left(failed)) => s"Skipped $name: ${failed.message}" }
    val notes = skipped ++ dependencies.notes
    def error(lines: Chunk[String]): ToolOutcome = ToolOutcome.error((lines ++ notes).mkString("\n"))
    val inWorkspaces = indexes.flatMap:
      case Indexed(_, root, Right(snapshot)) =>
        snapshot.definitions.map(definition => definition.copy(location = FindSymbol.under(root, definition.location)))
      case _ => Chunk.empty
    // Their definitions' lines are from the last good parse, not the file on disk.
    val failedAt: Map[Location, FailedFile] = indexes
      .flatMap:
        case Indexed(_, root, Right(snapshot)) =>
          snapshot.failedFiles.map(file => Location.Workspace(root / file.path) -> file.copy(path = root / file.path))
        case _ => Chunk.empty
      .toMap
    def isStale(definition: Definition): Boolean = failedAt.contains(definition.location)
    // Distinct: a workspace in a subfolder of another lists its files twice.
    val definitions = inWorkspaces.distinct ++ dependencies.definitions
    // Names only in failed files count when nothing else matches.
    val freshNames = Lookup.named(definitions.filterNot(isStale), input.name).map(_.name).toSet
    val matched =
      if freshNames.isEmpty then Lookup.named(definitions, input.name)
      else definitions.filter(definition => freshNames.contains(definition.name))
    val names = matched.map(_.name).distinct
    if skipped.nonEmpty && skipped.size == indexes.size then ToolOutcome.error(skipped.mkString("\n"))
    else if names.isEmpty then error(Chunk(missing(input.name, definitions)))
    else if names.size > 1 then error(several(input.name, matched))
    else
      val modules = classpaths.filterNot(_.module.isSbtBuild).distinct
      Inspect.ordered(modules, input.module) match
        case Left(problem) => error(Chunk(problem))
        case Right(order)  =>
          val (stale, fresh) = matched.partition(isStale)
          val failures = stale
            .map(_.location)
            .distinct
            .map(failedAt)
            .map(file => s"Not shown, as ${file.path} failed to parse: ${file.error.message}")
          if fresh.isEmpty then error(failures)
          else
            val chosen = choose(fresh, order)
            Abort.recover[FileSystemException](failed => error(Chunk(failed.getMessage))):
              Kyo
                .foreach(chosen.definitions.map(_.location).distinct): location =>
                  read(location).map(text => location -> Chunk.from(text.split("\n", -1)))
                .map: files =>
                  val linesAt = files.toMap
                  val blocks = chosen.definitions.map: definition =>
                    shown(definition, chosen.copies, linesAt(definition.location), input.limit, input.docs)
                  val shownText =
                    (blocks :+ (failures ++ notes).mkString("\n")).filter(_.nonEmpty).mkString("\n\n")
                  ToolOutcome.ok(McpContent.Text(shownText))
      end match
    end if
  end reply

  /** The workspaces' definitions, as the index doesn't know their modules. Without any, those in the first jar on a
    * classpath in `order`; else the first jar's, listing the other jars.
    */
  private def choose(matched: Chunk[Definition], order: Chunk[ModuleClasspath]): Chosen =
    def jar(definition: Definition): Maybe[Path] = definition.location match
      case _: Location.Workspace           => Absent
      case dependency: Location.Dependency => Present(dependency.jar)
    def in(chosen: Maybe[Path]): Chunk[Definition] = matched.filter(jar(_) == chosen)
    val copies = matched
      .collect { case Definition(_, _, dependency: Location.Dependency, _, _, _) => dependency }
      .distinctBy(_.jar)
    val jars = copies.map(_.jar)
    // Classpath order: the compiler uses the first copy.
    def held(module: ModuleClasspath): Option[Path] =
      module.classpath.view.flatMap(binary => jars.find(Lookup.isBinary(_, binary))).headOption
    if matched.exists(jar(_).isEmpty) then Chosen(in(Absent), copies = Chunk.empty)
    else
      order.view.flatMap(held).headOption match
        case Some(onClasspath) => Chosen(in(Present(onClasspath)), copies = Chunk.empty)
        case None              => Chosen(in(Present(jars.head)), copies.drop(1))
  end choose

  /** That no definition is named `name`, and to call inspect when it may be a type's inherited member. */
  private def missing(name: String, definitions: Chunk[Definition]): String =
    val none = s"""No definition is named "$name"."""
    val owner = name.take(name.lastIndexOf('.').max(0))
    val types = definitions.filter(definition => Inspect.inspectedKinds.contains(definition.kind))
    if owner.isEmpty || Lookup.named(types, owner).isEmpty then none
    else s"""$none If $owner inherits it, call inspect with "$name" to see where it's declared."""

  /** That `name` names several definitions, the first `listedNames` of `matched`'s full names. */
  private def several(name: String, matched: Chunk[Definition]): Chunk[String] =
    val first = matched.distinctBy(_.name)
    val listed = first
      .take(listedNames)
      .map: definition =>
        val place = FindSymbol.place(definition.location, definition.line, copies = Chunk.empty)
        s"${FindSymbol.kindName(definition.kind)}  ${definition.name}  $place"
    val more = if first.size > listedNames then Chunk(s"… ${first.size - listedNames} more") else Chunk.empty
    (s""""$name" names several definitions; call get-source with a full name:""" +: listed) ++ more

  /** The location line, listing `copies`, then the first `limit` lines (Scaladoc if `docs`) without their shared
    * indentation.
    */
  private def shown(
      definition: Definition,
      copies: Chunk[Location.Dependency],
      file: Chunk[String],
      limit: Int,
      docs: Boolean
  ): String =
    val first = definition.lines.first.value
    val docFirst = if docs then scaladocStart(file, first - 1).getOrElse(first) else first
    val range = LineRange(SourceLine(docFirst), definition.lines.last)
    val lines = file.slice(docFirst - 1, definition.lines.last.value).map(_.stripSuffix("\r"))
    val kept = lines.take(limit.max(0))
    val more = lines.size - kept.size
    val cut =
      if more > 0 then Chunk(s"… $more more ${if more == 1 then "line" else "lines"}, raise limit") else Chunk.empty
    ((FindSymbol.place(definition.location, range, copies) +: dedented(kept)) ++ cut).mkString("\n")
  end shown

  /** The first line of the Scaladoc ending on `file`'s line `last`, if one does; block comments nest. */
  private def scaladocStart(file: Chunk[String], last: Int): Maybe[Int] =
    def count(text: String, token: String): Int = text.sliding(2).count(_ == token)
    @tailrec def opener(line: Int, depth: Int): Maybe[Int] =
      if line < 1 then Absent
      else
        val text = file(line - 1)
        val open = depth + count(text, "*/") - count(text, "/*")
        if open > 0 then opener(line - 1, open)
        else if open == 0 && text.trim.startsWith("/**") then Present(line)
        else Absent
    if last >= 1 && file(last - 1).trim.endsWith("*/") then opener(last, depth = 0) else Absent

  private def read(location: Location)(using Frame): String < (Sync & Abort[FileSystemException]) =
    location match
      case Location.Workspace(path)              => Path.runReadOnly(path.read)
      case Location.Dependency(jar, _, _, entry) =>
        Sync
          .defer:
            Abort.catching[IOException](FileIOException(jar, FileSystemOperation.Read, _)):
              Using.resource(ZipFile(jar.toString)): zip =>
                Maybe(zip.getEntry(entry.value)).map: found =>
                  Using.resource(zip.getInputStream(found))(stream => String(stream.readAllBytes(), UTF_8))
          .map(_.fold(Abort.fail(FileNotFoundException(jar / entry.value)))(text => text))

  private def dedented(lines: Chunk[String]): Chunk[String] =
    val indent = lines.filterNot(_.isBlank).map(_.takeWhile(_.isWhitespace).length).minOption.getOrElse(0)
    lines.map(line => if line.isBlank then "" else line.drop(indent))
end GetSource
