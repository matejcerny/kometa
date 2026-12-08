package kometa.server

import java.util.Locale
import kometa.Definition
import kometa.FailedFile
import kometa.GitFailed
import kometa.IndexSnapshot
import kometa.Kind
import kometa.Location
import kometa.Search
import kyo.*
import kyo.McpHandler.ToolAnnotations
import kyo.McpHandler.ToolOutcome
import kyo.schema.doc

private[server] object FindSymbol:
  final case class Input(
      @doc(
        "Case-insensitive name; exact matches first, then prefix, then contains, each with matching case first, then main sources, test sources and dependencies. In dependencies, contains matches the simple name only."
      ) query: String,
      @doc(
        "Kinds to keep, empty for all: class, trait, object, enum, enumcase, method, extension, val, var, type, given."
      ) kinds: Chunk[String] = Chunk.empty,
      @doc("Most hits to return.") limit: Int = Search.DefaultLimit,
      @doc("Names or paths of the workspaces to search, empty for all.") workspaces: Chunk[String] = Chunk.empty
  ) derives Schema

  /** A searched workspace's snapshot, or why its files could not be listed. */
  final case class Indexed(name: String, root: Path, snapshot: Either[GitFailed, IndexSnapshot])

  /** A hit, with its copies in other jars. */
  final private case class Hit(definition: Definition, copies: Chunk[Location.Dependency])

  private val kindsByName: Map[String, Kind] = Kind.values.map(kind => kindName(kind) -> kind).toMap

  def handler(workspaces: Workspaces, dependencies: DependencyIndex)(using
      Frame
  ): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "find-symbol",
      description =
        s"Finds definitions in the workspaces by name. Works before the build is loaded, also searching the dependencies' sources jars saved by the last launch; once it is loaded, also searches generated sources and the current sources jars, and skips Scala 2 modules. Jars still indexing are counted, not waited for.\n${workspaces.listing}",
      annotations = ToolAnnotations(readOnlyHint = Present(true))
    ): input =>
      Kyo
        .foreach(input.workspaces)(nameOrPath => workspaces.find(nameOrPath).map(_.toRight(nameOrPath)))
        .map: found =>
          val (unknown, named) = found.partitionMap(identity)
          if unknown.nonEmpty then ToolOutcome.error(workspaces.unknown(unknown))
          else
            val covered = if named.isEmpty then workspaces.all else workspaces.all.filter(named.contains)
            Progress.run(s"Indexing ${covered.map(_.name).mkString(", ")}")(_ => search(covered, dependencies, input))

  /** Searches `covered` and their sources jars, without waiting for jars still indexing. */
  def search(covered: Chunk[Workspace], dependencies: DependencyIndex, input: Input)(using
      Frame
  ): ToolOutcome < Async =
    for
      indexes <- Async.foreach(covered)(index)
      // Workspaces may list the same jars.
      jars <- Kyo.foreach(covered)(_.sourcesJars.get).map(_.flatten.distinct)
      (_, known) = kinds(input)
      matches <- dependencies.search(jars, input.query, known, input.limit)
    yield reply(indexes, matches, input)

  def reply(indexes: Chunk[Indexed], dependencies: DependencyMatches, input: Input)(using Frame): ToolOutcome =
    val (unknown, known) = kinds(input)
    val skipped = indexes.collect { case Indexed(name, _, Left(failed)) => s"Skipped $name: ${failed.message}" }
    if unknown.nonEmpty then
      ToolOutcome.error(
        s"Unknown kinds: ${unknown.mkString(", ")}. Known: ${kindsByName.keys.toList.sorted.mkString(", ")}."
      )
    else if skipped.size == indexes.size then ToolOutcome.error(skipped.mkString("\n"))
    else
      val snapshots = indexes.collect { case Indexed(_, root, Right(snapshot)) => (root, snapshot) }
      val topHits = snapshots.flatMap: (root, snapshot) =>
        Search(snapshot.definitions, input.query, known, input.limit)
          .map(hit => hit.copy(location = under(root, hit.location)))
      // Re-ranks each workspace's top hits with the dependencies': rank depends on the hit only.
      // Distinct: a workspace in a subfolder of another lists its files twice.
      val ranked = Search(topHits.distinct ++ dependencies.definitions, input.query, known, limit = Int.MaxValue)
      val hits = collapsed(ranked).take(input.limit)
      val failedFiles = snapshots
        .flatMap((root, snapshot) => snapshot.failedFiles.map(file => file.copy(path = root / file.path)))
        .distinct
      ToolOutcome.ok(McpContent.Text(render(input.query, hits, failedFiles, skipped, dependencies.pending)))
    end if
  end reply

  /** The unknown names, and the kinds the others name. */
  private def kinds(input: Input): (Chunk[String], Set[Kind]) =
    val (unknown, known) =
      input.kinds.partitionMap(name => kindsByName.get(name.toLowerCase(Locale.ROOT)).toRight(name))
    (unknown, known.toSet)

  private def index(workspace: Workspace)(using Frame): Indexed < Async =
    Abort
      .recover[GitFailed](failed => Left(failed))(workspace.index.refresh.map(Right(_)))
      .map(Indexed(workspace.name, workspace.path, _))

  private def render(
      query: String,
      hits: Chunk[Hit],
      failedFiles: Chunk[FailedFile],
      skipped: Chunk[String],
      pendingJars: Int
  ): String =
    val hitLines =
      if hits.isEmpty then Chunk(s"""No symbols match "$query".""")
      else
        hits.map: hit =>
          val definition = hit.definition
          val shown = place(definition.location, definition.line, hit.copies)
          s"${kindName(definition.kind)}  ${definition.name}  $shown\n        ${definition.signature}"
    val failedLines =
      if failedFiles.isEmpty then Chunk.empty
      else
        "Failed to parse, searched by their last good symbols:" +:
          failedFiles.map(file => s"  ${file.path}: ${file.error.message}")
    val pendingLines =
      if pendingJars == 0 then Chunk.empty
      else Chunk(s"$pendingJars ${if pendingJars == 1 then "jar" else "jars"} still indexing.")
    (hitLines ++ failedLines ++ skipped ++ pendingLines).mkString("\n")
  end render

  private def under(root: Path, location: Location): Location = location match
    case Location.Workspace(path)        => Location.Workspace(root / path)
    case dependency: Location.Dependency => dependency

  /** Keeps each dependency definition where it ranks best, with its copies. */
  private def collapsed(ranked: Chunk[Definition]): Chunk[Hit] =
    // The n-th same-key definition in a jar pairs with the n-th in each other jar.
    val ordinals: Map[Definition, Int] = ranked
      .collect:
        case definition @ Definition(_, _, Location.Dependency(jar, _, _, _), _, _) =>
          (DependencyIndex.copyKey(definition), jar) -> definition
      .groupMap(_._1)(_._2)
      .values
      .flatMap(_.zipWithIndex)
      .toMap
    def key(definition: Definition): Definition | (DependencyIndex.CopyKey, Int) = definition.location match
      case _: Location.Workspace  => definition
      case _: Location.Dependency => (DependencyIndex.copyKey(definition), ordinals(definition))
    val byKey = ranked.groupBy(key)
    ranked
      .distinctBy(key)
      .map: first =>
        val copies =
          byKey(key(first)).drop(1).collect { case Definition(_, _, copy: Location.Dependency, _, _) => copy }
        Hit(first, Chunk.from(copies))
  end collapsed

  private def place(location: Location, line: Int, copies: Chunk[Location.Dependency]): String = location match
    case Location.Workspace(path)   => s"$path:$line"
    case shown: Location.Dependency =>
      val also = if copies.isEmpty then "" else copies.map(copyName(shown, _)).mkString(" (also ", ", ", ")")
      s"${coordinates(shown)} ${shown.entry}:$line$also"

  /** Only the version for another version of `shown`'s artifact. */
  private def copyName(shown: Location.Dependency, copy: Location.Dependency): String = copy.version match
    case Present(version) if copy.artifact == shown.artifact => version
    case _                                                   => coordinates(copy)

  private def coordinates(dependency: Location.Dependency): String =
    dependency.artifact + dependency.version.fold("")(":" + _)

  private def kindName(kind: Kind): String = kind.toString.toLowerCase(Locale.ROOT)
end FindSymbol
