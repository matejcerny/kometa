package kometa.server

import java.util.Locale
import kometa.Definition
import kometa.FailedFile
import kometa.GitFailed
import kometa.IndexSnapshot
import kometa.Kind
import kometa.Search
import kyo.*
import kyo.McpHandler.ToolAnnotations
import kyo.McpHandler.ToolOutcome
import kyo.schema.doc

private[server] object FindSymbol:
  final case class Input(
      @doc(
        "Case-insensitive name; exact matches first, then prefix, then contains, each with matching case and main sources first."
      ) query: String,
      @doc(
        "Kinds to keep, empty for all: class, trait, object, enum, enumcase, method, extension, val, var, type, given."
      ) kinds: Chunk[String] = Chunk.empty,
      @doc("Most hits to return.") limit: Int = Search.DefaultLimit,
      @doc("Names or paths of the workspaces to search, empty for all.") workspaces: Chunk[String] = Chunk.empty
  ) derives Schema

  /** A searched workspace's snapshot, or why its files could not be listed. */
  final case class Indexed(name: String, root: Path, snapshot: Either[GitFailed, IndexSnapshot])

  private val kindsByName: Map[String, Kind] = Kind.values.map(kind => kindName(kind) -> kind).toMap

  def handler(workspaces: Workspaces)(using Frame): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "find-symbol",
      description =
        s"Finds definitions in the workspaces by name. Works before the build is loaded; once it is, also searches generated sources and skips Scala 2 modules.\n${workspaces.listing}",
      annotations = ToolAnnotations(readOnlyHint = Present(true))
    ): input =>
      Kyo
        .foreach(input.workspaces)(nameOrPath => workspaces.find(nameOrPath).map(_.toRight(nameOrPath)))
        .map: found =>
          val (unknown, named) = found.partitionMap(identity)
          if unknown.nonEmpty then ToolOutcome.error(workspaces.unknown(unknown))
          else
            val covered = if named.isEmpty then workspaces.all else workspaces.all.filter(named.contains)
            Progress
              .run(s"Indexing ${covered.map(_.name).mkString(", ")}")(_ => Async.foreach(covered)(index))
              .map(reply(_, input))

  def reply(indexes: Chunk[Indexed], input: Input)(using Frame): ToolOutcome =
    val (unknown, known) =
      input.kinds.partitionMap(name => kindsByName.get(name.toLowerCase(Locale.ROOT)).toRight(name))
    val skipped = indexes.collect { case Indexed(name, _, Left(failed)) => s"Skipped $name: ${failed.message}" }
    if unknown.nonEmpty then
      ToolOutcome.error(
        s"Unknown kinds: ${unknown.mkString(", ")}. Known: ${kindsByName.keys.toList.sorted.mkString(", ")}."
      )
    else if skipped.size == indexes.size then ToolOutcome.error(skipped.mkString("\n"))
    else
      val snapshots = indexes.collect { case Indexed(_, root, Right(snapshot)) => (root, snapshot) }
      val topHits = snapshots.flatMap: (root, snapshot) =>
        Search(snapshot.definitions, input.query, known.toSet, input.limit).map(hit => hit.copy(path = root / hit.path))
      // Re-ranks each workspace's top hits: rank depends on the hit only.
      // Distinct: a workspace in a subfolder of another lists its files twice.
      val hits = Search(topHits.distinct, input.query, known.toSet, input.limit)
      val failedFiles = snapshots
        .flatMap((root, snapshot) => snapshot.failedFiles.map(file => file.copy(path = root / file.path)))
        .distinct
      ToolOutcome.ok(McpContent.Text(render(input.query, hits, failedFiles, skipped)))
    end if
  end reply

  private def index(workspace: Workspace)(using Frame): Indexed < Async =
    Abort
      .recover[GitFailed](failed => Left(failed))(workspace.index.refresh.map(Right(_)))
      .map(Indexed(workspace.name, workspace.path, _))

  private def render(
      query: String,
      hits: Chunk[Definition],
      failedFiles: Chunk[FailedFile],
      skipped: Chunk[String]
  ): String =
    val hitLines =
      if hits.isEmpty then Chunk(s"""No symbols match "$query".""")
      else hits.map(hit => s"${kindName(hit.kind)}  ${hit.name}  ${hit.path}:${hit.line}\n        ${hit.signature}")
    val failedLines =
      if failedFiles.isEmpty then Chunk.empty
      else
        "Failed to parse, searched by their last good symbols:" +:
          failedFiles.map(file => s"  ${file.path}: ${file.error.message}")
    (hitLines ++ failedLines ++ skipped).mkString("\n")
  end render

  private def kindName(kind: Kind): String = kind.toString.toLowerCase(Locale.ROOT)
end FindSymbol
