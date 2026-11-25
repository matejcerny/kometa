package kometa.server

import java.util.Locale
import kometa.Definition
import kometa.FailedFile
import kometa.GitFailed
import kometa.IndexSnapshot
import kometa.Kind
import kometa.Search
import kometa.SymbolIndex
import kyo.*
import kyo.McpHandler.ToolAnnotations
import kyo.McpHandler.ToolOutcome
import kyo.schema.doc

private[server] object FindSymbol:
  final case class Input(
      @doc("Case-insensitive name; exact matches first, then prefix, then contains.") query: String,
      @doc(
        "Kinds to keep, empty for all: class, trait, object, enum, enumcase, method, extension, val, var, type, given."
      ) kinds: Chunk[String] = Chunk.empty,
      @doc("Most hits to return.") limit: Int = Search.DefaultLimit
  ) derives Schema

  private val kindsByName: Map[String, Kind] = Kind.values.map(kind => kindName(kind) -> kind).toMap

  def handler(index: SymbolIndex)(using Frame): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "find-symbol",
      description = "Finds definitions in the workspace by name. Works before the build is loaded.",
      annotations = ToolAnnotations(readOnlyHint = Present(true))
    ): input =>
      Abort.recover[GitFailed](failed => ToolOutcome.error(failed.message))(index.refresh.map(reply(_, input)))

  def reply(snapshot: IndexSnapshot, input: Input): ToolOutcome =
    val (unknown, known) =
      input.kinds.partitionMap(name => kindsByName.get(name.toLowerCase(Locale.ROOT)).toRight(name))
    if unknown.nonEmpty then
      ToolOutcome.error(
        s"Unknown kinds: ${unknown.mkString(", ")}. Known: ${kindsByName.keys.toList.sorted.mkString(", ")}."
      )
    else
      val hits = Search(snapshot.definitions, input.query, known.toSet, input.limit)
      ToolOutcome.ok(McpContent.Text(render(input.query, hits, snapshot.failedFiles)))

  private def render(query: String, hits: Chunk[Definition], failedFiles: Chunk[FailedFile]): String =
    val hitLines =
      if hits.isEmpty then Chunk(s"""No symbols match "$query".""")
      else hits.map(hit => s"${kindName(hit.kind)}  ${hit.name}  ${hit.path}:${hit.line}\n        ${hit.signature}")
    val failedLines =
      if failedFiles.isEmpty then Chunk.empty
      else
        "Failed to parse, searched by their last good symbols:" +:
          failedFiles.map(file => s"  ${file.path}: ${file.error.message}")
    (hitLines ++ failedLines).mkString("\n")

  private def kindName(kind: Kind): String = kind.toString.toLowerCase(Locale.ROOT)
end FindSymbol
