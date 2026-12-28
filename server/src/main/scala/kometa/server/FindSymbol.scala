package kometa.server

import java.util.Locale
import kometa.Search
import kometa.domain.{ Definition, FailedFile, GitFailed, Kind, LineRange, Location, SourceLine }
import kometa.server.domain.{ DependenciesUnavailable, DependencyMatches, FindSymbolInput as Input, Indexed, Workspace }
import kyo.*
import kyo.McpHandler.{ ToolAnnotations, ToolOutcome }

private[server] object FindSymbol:

  /** A hit, with its copies in other jars. */
  final private case class Hit(definition: Definition, copies: Chunk[Location.Dependency])

  private val kindsByName: Map[String, Kind] = Kind.values.map(kind => kindName(kind) -> kind).toMap

  def handler(
      workspaces: Workspaces,
      dependencies: DependencyIndex,
      fetcher: ArtifactFetcher,
      finder: ArtifactFinder
  )(using
      Frame
  ): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "find-symbol",
      description = "Find definitions by name in workspace and dependency sources.",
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
                Progress.run(s"Indexing ${covered.map(_.name).mkString(", ")}")(_ =>
                  search(covered, dependencies, input)
                )

  /** Searches only `artifact`'s sources jar, waiting for its index. */
  def inArtifact(
      artifact: String,
      fetcher: ArtifactFetcher,
      finder: ArtifactFinder,
      dependencies: DependencyIndex,
      input: Input
  )(using
      Frame
  ): ToolOutcome < Async =
    val combined = if input.workspaces.nonEmpty then Chunk("workspaces") else Chunk.empty
    val (_, known) = kinds(input)
    ArtifactSources
      .sourcesJar(artifact, combined, fetcher, finder)
      .map:
        case Left(problem) => ToolOutcome.error(problem)
        case Right(jar)    =>
          Abort.recover[DependenciesUnavailable](problem => ToolOutcome.error(problem.message)):
            dependencies
              .awaitSearch(jar, input.query, known, input.limit)
              .map(found => reply(indexes = Chunk.empty, DependencyMatches.Found(found, pending = 0), input))
  end inArtifact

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
    else if skipped.nonEmpty && skipped.size == indexes.size then ToolOutcome.error(skipped.mkString("\n"))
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
      ToolOutcome.ok(McpContent.Text(render(input.query, hits, failedFiles, skipped ++ dependencies.notes)))
    end if
  end reply

  /** The unknown names, and the kinds the others name. */
  private def kinds(input: Input): (Chunk[String], Set[Kind]) =
    val (unknown, known) =
      input.kinds.partitionMap(name => kindsByName.get(name.toLowerCase(Locale.ROOT)).toRight(name))
    (unknown, known.toSet)

  def index(workspace: Workspace)(using Frame): Indexed < Async =
    Abort
      .recover[GitFailed](failed => Left(failed))(workspace.index.refresh.map(Right(_)))
      .map(Indexed(workspace.name, workspace.path, _))

  private def render(
      query: String,
      hits: Chunk[Hit],
      failedFiles: Chunk[FailedFile],
      notes: Chunk[String]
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
    (hitLines ++ failedLines ++ notes).mkString("\n")
  end render

  def under(root: Path, location: Location): Location = location match
    case Location.Workspace(path)        => Location.Workspace(root / path)
    case dependency: Location.Dependency => dependency

  /** Keeps each dependency definition where it ranks best, with its copies. */
  private def collapsed(ranked: Chunk[Definition]): Chunk[Hit] =
    // The n-th same-key definition in a jar pairs with the n-th in each other jar.
    val ordinals: Map[Definition, Int] = ranked
      .collect:
        case definition @ Definition(_, _, Location.Dependency(jar, _, _, _), _, _, _) =>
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
          byKey(key(first)).drop(1).collect { case Definition(_, _, copy: Location.Dependency, _, _, _) => copy }
        Hit(first, Chunk.from(copies))
  end collapsed

  def place(location: Location, line: SourceLine, copies: Chunk[Location.Dependency]): String =
    placed(location, line.value.toString, copies)

  /** Like the line's `place`, with `first-last` for several lines. */
  def place(location: Location, lines: LineRange, copies: Chunk[Location.Dependency]): String =
    val shown =
      if lines.first == lines.last then lines.first.value.toString else s"${lines.first.value}-${lines.last.value}"
    placed(location, shown, copies)

  private def placed(location: Location, lines: String, copies: Chunk[Location.Dependency]): String =
    location match
      case Location.Workspace(path)   => s"$path:$lines"
      case shown: Location.Dependency =>
        val also = if copies.isEmpty then "" else copies.map(copyName(shown, _)).mkString(" (also ", ", ", ")")
        s"${coordinates(shown)} ${shown.entry}:$lines$also"

  /** Only the version for another version of `shown`'s artifact. */
  private def copyName(shown: Location.Dependency, copy: Location.Dependency): String = copy.version match
    case Present(version) if copy.artifact == shown.artifact => version.value
    case _                                                   => coordinates(copy)

  private def coordinates(dependency: Location.Dependency): String =
    dependency.artifact.value + dependency.version.fold("")(":" + _.value)

  def kindName(kind: Kind): String = kind.toString.toLowerCase(Locale.ROOT)
end FindSymbol
