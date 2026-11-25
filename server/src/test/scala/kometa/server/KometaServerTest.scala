package kometa.server

import kometa.GitFailed
import kometa.TestRepository.*
import kometa.bsp.BspClient
import kyo.*
import kyo.test.*

class KometaServerTest extends Test[Any]:
  private val initialize =
    """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"test","version":"0"}}}"""
  private val initialized = """{"jsonrpc":"2.0","method":"notifications/initialized"}"""

  // Keeps real sbt out of the tests.
  private val connecting = Async.never[BspClient]

  "answers initialize as kometa and returns when stdin closes" in:
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(Console.withIn(Chunk(initialize))(KometaServer.serve(repository, connecting)))
    yield
      val lines = output.stdOut.linesIterator.toList
      assert(lines.size == 1 && lines.head.contains(""""name":"kometa""""), output.toString)

  "starts connecting to sbt at launch and answers meanwhile" in:
    for
      repository <- gitRepository
      started <- Promise.init[Unit, Any]
      connector = started.completeUnitDiscard.andThen(connecting)
      (output, _) <- Console.withOut(Console.withIn(Chunk(initialize))(KometaServer.serve(repository, connector)))
      connected <- started.done
    yield assert(connected && output.stdOut.contains(""""name":"kometa""""), output.toString)

  "keeps serving after an unknown notification" in:
    val input = Chunk(
      initialize,
      initialized,
      """{"jsonrpc":"2.0","method":"notifications/unknown"}""",
      """{"jsonrpc":"2.0","id":2,"method":"ping"}"""
    )
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(Console.withIn(input)(KometaServer.serve(repository, connecting)))
    yield assert(output.stdOut.linesIterator.exists(_.contains(""""id":2""")), output.toString)

  "lists find-symbol as read-only, with query required" in:
    val input = Chunk(initialize, initialized, """{"jsonrpc":"2.0","id":2,"method":"tools/list"}""")
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(Console.withIn(input)(KometaServer.serve(repository, connecting)))
    yield
      val tools = Json.decode[ToolsReply](secondReply(output)).map(_.result.tools)
      val properties = Map("query" -> Property("string"), "kinds" -> Property("array"), "limit" -> Property("integer"))
      val expected = Chunk(
        ListedTool(
          name = "find-symbol",
          inputSchema = InputSchema(properties, required = Chunk("query")),
          annotations = Annotations(readOnlyHint = true)
        )
      )
      assert(tools == Result.succeed(expected), s"$tools\n$output")

  "find-symbol finds definitions in the workspace" in:
    for
      repository <- gitRepository
      _ <- write(repository, "src/Alpha.scala", text = "object Alpha:\n  def beta(x: Int): Int = x\n")
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta"}"""))(KometaServer.serve(repository, connecting))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(
        Chunk(TextContent("text", "method  Alpha.beta  src/Alpha.scala:2\n        def beta(x: Int): Int")),
        isError = false
      )
      assert(result == Result.succeed(expected), s"$result\n$output")

  "find-symbol returns at most limit hits" in:
    val source = "object Alpha:\n  def beta(x: Int): Int = x\n  def betaTwo(x: Int): Int = x\n"
    for
      repository <- gitRepository
      _ <- write(repository, "src/Alpha.scala", text = source)
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta","limit":1}"""))(KometaServer.serve(repository, connecting))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(
        Chunk(TextContent("text", "method  Alpha.beta  src/Alpha.scala:2\n        def beta(x: Int): Int")),
        isError = false
      )
      assert(result == Result.succeed(expected), s"$result\n$output")

  "find-symbol answers a git failure with a tool error" in:
    for
      folder <- Path.run(Path.tempDir("kometa-no-git"))
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta"}"""))(Scope.run(KometaServer.serveStdio(folder, connecting)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val failed = result.exists: toolResult =>
        toolResult.isError && toolResult.content.map(_.text).mkString.startsWith(s"git ls-files failed in $folder: ")
      assert(failed, s"$result\n$output")

  "logs to .local/state/kometa, which git ignores" in:
    for
      repository <- gitRepository
      _ <- Console.withOut(Console.withIn(Chunk.empty[String])(KometaServer.serve(repository, connecting)))
      _ <- Log.flush
      log <- Path.runReadOnly((repository / ".local" / "state" / "kometa" / "kometa.log").read)
      _ <- write(repository, "kometa.log")
      status <- Command("git", "status", "--porcelain").cwd(repository).stdin("").text
    yield assert(log.contains("Serving") && status.trim == "?? kometa.log", s"$log\n$status")

  "a folder outside git is refused" in:
    for
      folder <- Path.run(Path.tempDir("kometa-no-git"))
      result <- Abort.run[GitFailed](Console.withIn(Chunk.empty[String])(KometaServer.serve(folder, connecting)))
    yield assert(result.isFailure, result.toString)

  private def findSymbol(arguments: String): Chunk[String] =
    val call =
      s"""{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"find-symbol","arguments":$arguments}}"""
    Chunk(initialize, initialized, call)

  private def secondReply(output: Console.Out): String =
    output.stdOut.linesIterator.find(_.contains(""""id":2""")).getOrElse("")
end KometaServerTest

// kyo's McpContent schema does not decode from JSON text.
final private case class ToolReply(jsonrpc: String, id: Int, result: ToolResult) derives Schema
final private case class ToolResult(content: Chunk[TextContent], isError: Boolean) derives Schema
final private case class TextContent(`type`: String, text: String) derives Schema

final private case class ToolsReply(result: ToolList) derives Schema
final private case class ToolList(tools: Chunk[ListedTool]) derives Schema
final private case class ListedTool(name: String, inputSchema: InputSchema, annotations: Annotations) derives Schema
final private case class InputSchema(properties: Map[String, Property], required: Chunk[String]) derives Schema
final private case class Property(`type`: String) derives Schema
final private case class Annotations(readOnlyHint: Boolean) derives Schema
