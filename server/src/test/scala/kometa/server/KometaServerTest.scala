package kometa.server

import kometa.GitFailed
import kometa.TestRepository.*
import kyo.*
import kyo.test.*

class KometaServerTest extends Test[Any]:
  private val initialize =
    """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"test","version":"0"}}}"""

  "answers initialize as kometa and returns when stdin closes" in:
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(Console.withIn(Chunk(initialize))(KometaServer.serve(repository)))
    yield
      val lines = output.stdOut.linesIterator.toList
      assert(lines.size == 1 && lines.head.contains(""""name":"kometa""""), output.toString)

  "keeps serving after an unknown notification" in:
    val input = Chunk(
      initialize,
      """{"jsonrpc":"2.0","method":"notifications/initialized"}""",
      """{"jsonrpc":"2.0","method":"notifications/unknown"}""",
      """{"jsonrpc":"2.0","id":2,"method":"ping"}"""
    )
    for
      repository <- gitRepository
      (output, _) <- Console.withOut(Console.withIn(input)(KometaServer.serve(repository)))
    yield assert(output.stdOut.linesIterator.exists(_.contains(""""id":2""")), output.toString)

  "a folder outside git is refused" in:
    for
      folder <- Path.run(Path.tempDir("kometa-no-git"))
      result <- Abort.run[GitFailed](Console.withIn(Chunk.empty[String])(KometaServer.serve(folder)))
    yield assert(result.isFailure, result.toString)
end KometaServerTest
