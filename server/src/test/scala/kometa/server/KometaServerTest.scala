package kometa.server

import kometa.TestRepository.*
import kometa.bsp.BspClient
import kyo.*
import kyo.test.*

class KometaServerTest extends Test[Any]:
  private val initialize =
    """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"test","version":"0"}}}"""
  private val initialized = """{"jsonrpc":"2.0","method":"notifications/initialized"}"""

  // Keeps real sbt out of the tests.
  private val connecting: Workspaces.Connector = _ => Async.never[BspClient]

  "answers initialize as kometa and returns when stdin closes" in:
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(
        Console.withIn(Chunk(initialize))(serve(Chunk(repository)))
      )
    yield
      val lines = output.stdOut.linesIterator.toList
      assert(lines.size == 1 && lines.head.contains(""""name":"kometa""""), output.toString)

  "starts connecting to sbt in every workspace at launch and answers meanwhile" in:
    for
      first <- gitRepository
      second <- gitRepository
      started <- AtomicRef.init(Set.empty[Path])
      connector: Workspaces.Connector = path => started.updateAndGet(_ + path).andThen(connecting(path))
      (output, _) <- Console.withOut(
        Console.withIn(Chunk(initialize))(serve(Chunk(first, second), connector))
      )
      connected <- started.get
    yield assert(
      connected == Set(first, second) && output.stdOut.contains(""""name":"kometa""""),
      s"$connected\n$output"
    )

  "keeps serving after an unknown notification" in:
    val input = Chunk(
      initialize,
      initialized,
      """{"jsonrpc":"2.0","method":"notifications/unknown"}""",
      """{"jsonrpc":"2.0","id":2,"method":"ping"}"""
    )
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(Console.withIn(input)(serve(Chunk(repository))))
    yield assert(output.stdOut.linesIterator.exists(_.contains(""""id":2""")), output.toString)

  "lists find-symbol as read-only, with query required" in:
    val input = Chunk(initialize, initialized, """{"jsonrpc":"2.0","id":2,"method":"tools/list"}""")
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(Console.withIn(input)(serve(Chunk(repository))))
    yield
      val tools = Json.decode[ToolsReply](secondReply(output)).map(_.result.tools)
      val properties = Map(
        "query" -> Property("string"),
        "kinds" -> Property("array"),
        "limit" -> Property("integer"),
        "workspaces" -> Property("array")
      )
      val expected = Chunk(
        ListedTool(
          name = "find-symbol",
          inputSchema = InputSchema(properties, required = Chunk("query")),
          annotations = Annotations(readOnlyHint = true)
        )
      )
      assert(tools == Result.succeed(expected), s"$tools\n$output")
    end for

  "find-symbol's description ends with every workspace's name and path" in:
    val input = Chunk(initialize, initialized, """{"jsonrpc":"2.0","id":2,"method":"tools/list"}""")
    for
      first <- gitRepository
      second <- gitRepository
      (output, _) <- Console.withOut(Console.withIn(input)(serve(Chunk(first, second))))
    yield
      val descriptions = Json.decode[DescribedToolsReply](secondReply(output)).map(_.result.tools.map(_.description))
      val listing = s"\nWorkspaces: ${first.name.getOrElse("")} ($first), ${second.name.getOrElse("")} ($second)."
      val listed = descriptions.exists(all => all.nonEmpty && all.forall(_.endsWith(listing)))
      assert(listed, s"$descriptions\n$output")

  "find-symbol finds definitions in the workspace, by absolute path" in:
    for
      repository <- gitRepository
      _ <- write(repository, "src/Alpha.scala", text = "object Alpha:\n  def beta(x: Int): Int = x\n")
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta"}"""))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(
        Chunk(TextContent("text", s"method  Alpha.beta  $repository/src/Alpha.scala:2\n        def beta(x: Int): Int")),
        isError = false
      )
      assert(result == Result.succeed(expected), s"$result\n$output")

  "find-symbol searches every workspace by default" in:
    for
      first <- gitRepository
      second <- gitRepository
      _ <- write(first, "src/Alpha.scala", text = "object Alpha:\n  def beta(x: Int): Int = x\n")
      _ <- write(second, "src/Gamma.scala", text = "object Gamma:\n  def beta(x: Int): Int = x\n")
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta"}"""))(serve(Chunk(first, second)))
      )
    yield
      val text = Json.decode[ToolReply](secondReply(output)).map(_.result.content.map(_.text).mkString)
      val found = text.exists: text =>
        text.contains(s"$first/src/Alpha.scala:2") && text.contains(s"$second/src/Gamma.scala:2")
      assert(found, s"$text\n$output")

  "find-symbol searches only the workspaces named, by name or path" in:
    for
      first <- gitRepository
      second <- gitRepository
      third <- gitRepository
      _ <- Kyo.foreachDiscard(Chunk(first, second, third)):
        write(_, "src/Alpha.scala", text = "object Alpha:\n  def beta(x: Int): Int = x\n")
      arguments = s"""{"query":"beta","workspaces":["${first.name.getOrElse("")}","$second"]}"""
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol(arguments))(serve(Chunk(first, second, third)))
      )
    yield
      val text = Json.decode[ToolReply](secondReply(output)).map(_.result.content.map(_.text).mkString)
      val found = text.exists: text =>
        text.contains(s"$first/") && text.contains(s"$second/") && !text.contains(s"$third/")
      assert(found, s"$text\n$output")

  "find-symbol answers an unknown workspace with an error listing the known names" in:
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta","workspaces":["missing"]}"""))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(
        Chunk(TextContent("text", s"Unknown workspaces: missing. Known: ${repository.name.getOrElse("")}.")),
        isError = true
      )
      assert(result == Result.succeed(expected), s"$result\n$output")

  "find-symbol returns at most limit hits" in:
    val source = "object Alpha:\n  def beta(x: Int): Int = x\n  def betaTwo(x: Int): Int = x\n"
    for
      repository <- gitRepository
      _ <- write(repository, "src/Alpha.scala", text = source)
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta","limit":1}"""))(serve(Chunk(repository)))
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val expected = ToolResult(
        Chunk(TextContent("text", s"method  Alpha.beta  $repository/src/Alpha.scala:2\n        def beta(x: Int): Int")),
        isError = false
      )
      assert(result == Result.succeed(expected), s"$result\n$output")

  "find-symbol answers a git failure in every workspace with a tool error" in:
    for
      folder <- Path.run(Path.tempDir("kometa-no-git"))
      (output, _) <- Console.withOut(
        Console.withIn(findSymbol("""{"query":"beta"}"""))(
          Scope.run(KometaServer.serveStdio(Chunk(folder), connecting))
        )
      )
    yield
      val result = Json.decode[ToolReply](secondReply(output)).map(_.result)
      val failed = result.exists: toolResult =>
        val text = toolResult.content.map(_.text).mkString
        toolResult.isError && text.startsWith(s"Skipped ${folder.name.getOrElse("")}: git ls-files failed in $folder: ")
      assert(failed, s"$result\n$output")

  "logs to a file of its own in the log folder, its workspaces first, nothing in the workspaces" in:
    for
      first <- gitRepository
      second <- gitRepository
      logFolder <- Path.run(Path.tempDir("kometa-logs"))
      _ <- Console.withOut(
        Console.withIn(Chunk.empty[String])(KometaServer.serve(Chunk(first, second), connecting, logFolder))
      )
      _ <- Log.flush
      logs <- Path.runReadOnly(logFolder.list)
      text <- Path.runReadOnly(Kyo.foreach(logs)(_.read)).map(_.mkString)
      status <- Command("git", "status", "--porcelain").cwd(first).stdin("").text
    yield
      val firstLine = text.linesIterator.nextOption().getOrElse("")
      assert(
        logs.size == 1 && firstLine.endsWith(s"Serving $first, $second") && status.isEmpty,
        s"$logs\n$text\n$status"
      )

  // Logs to a fresh folder, not the user's.
  private def serve(workspaces: Chunk[Path], connector: Workspaces.Connector = connecting)(using
      Frame
  ): Unit < (Async & Scope & Abort[FileSystemException]) =
    Path.run(Path.tempDir("kometa-logs")).map(KometaServer.serve(workspaces, connector, _))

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

final private case class DescribedToolsReply(result: DescribedToolList) derives Schema
final private case class DescribedToolList(tools: Chunk[DescribedTool]) derives Schema
final private case class DescribedTool(description: String) derives Schema
