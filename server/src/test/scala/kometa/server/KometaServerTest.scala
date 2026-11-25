package kometa.server

import kometa.GitFailed
import kometa.TestRepository.*
import kometa.bsp.BspClient
import kyo.*
import kyo.test.*

class KometaServerTest extends Test[Any]:
  private val initialize =
    """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"test","version":"0"}}}"""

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
      """{"jsonrpc":"2.0","method":"notifications/initialized"}""",
      """{"jsonrpc":"2.0","method":"notifications/unknown"}""",
      """{"jsonrpc":"2.0","id":2,"method":"ping"}"""
    )
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(Console.withIn(input)(KometaServer.serve(repository, connecting)))
    yield assert(output.stdOut.linesIterator.exists(_.contains(""""id":2""")), output.toString)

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
end KometaServerTest
