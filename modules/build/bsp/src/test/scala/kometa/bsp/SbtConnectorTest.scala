package kometa.bsp

import java.nio.charset.StandardCharsets.UTF_8
import kyo.*
import kyo.test.*

class SbtConnectorTest extends Test[Any]:
  "wire over cat returns a sent frame whole" in:
    // Larger than a pipe buffer.
    val frame = Chunk.from(("Content-Length: 100000\r\n\r\n" + "x" * 100000).getBytes(UTF_8))
    for
      process <- Command("cat").pipeStdin.spawn
      wire = SbtConnector.wire(process, record = _ => ())
      reading <- Fiber.initUnscoped(wire.incoming.run)
      _ <- wire.send(frame)
      _ <- wire.close
      received <- reading.get
    yield assert(received.flattenChunk == frame, s"${received.map(_.size).sum} bytes")

  "wire send after the process exits fails with Closed" in:
    for
      process <- Command("true").pipeStdin.spawn
      _ <- process.waitFor
      result <- Abort.run[Closed](SbtConnector.wire(process, record = _ => ()).send(Chunk.from("{}".getBytes(UTF_8))))
    yield assert(result.failure.isDefined, result.toString)
end SbtConnectorTest
