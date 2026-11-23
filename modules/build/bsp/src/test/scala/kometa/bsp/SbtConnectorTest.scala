package kometa.bsp

import java.nio.charset.StandardCharsets.UTF_8
import kyo.*
import kyo.test.*

class SbtConnectorTest extends Test[Any]:
  "sbt before 1.4 is rejected" in:
    for
      old <- checkVersion("1.3.13")
      ancient <- checkVersion("0.13.18")
    yield
      assert(old.failure == Present(ConnectionFailed("sbt 1.3 has no BSP; use sbt 1.4+")), old.toString)
      assert(ancient.failure == Present(ConnectionFailed("sbt 0.13 has no BSP; use sbt 1.4+")), ancient.toString)

  "sbt 1.4 and later passes, compared numerically" in:
    for results <- Kyo.foreach(Chunk("1.4.0", "1.10.0", "2.1.0"))(checkVersion)
    yield results.foreach(result => assert(result.isSuccess, result.toString))

  "a missing build.properties, or one without sbt.version, passes" in:
    for
      missing <- checkProperties(contents = Absent)
      unversioned <- checkProperties(Present("scala.version=3.7.0\n"))
    yield
      assert(missing.isSuccess, missing.toString)
      assert(unversioned.isSuccess, unversioned.toString)

  "leading spaces are accepted and a commented-out version is ignored" in:
    for
      indented <- checkProperties(Present("  sbt.version=1.3.13\n"))
      commented <- checkProperties(Present("#sbt.version=0.13.18\nsbt.version=1.10.0\n"))
    yield
      assert(indented.failure == Present(ConnectionFailed("sbt 1.3 has no BSP; use sbt 1.4+")), indented.toString)
      assert(commented.isSuccess, commented.toString)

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

  private def checkVersion(version: String)(using
      Frame
  ): Result[ConnectionFailed, Unit] < (Sync & Scope & Abort[FileSystemException]) =
    checkProperties(Present(s"sbt.version=$version\n"))

  private def checkProperties(contents: Maybe[String])(using
      Frame
  ): Result[ConnectionFailed, Unit] < (Sync & Scope & Abort[FileSystemException]) =
    for
      workspace <- Path.run(Path.tempDir("kometa-sbt-version"))
      properties = workspace / "project" / "build.properties"
      _ <- contents match
        case Present(text) => Path.run(properties.write(text, Path.WriteOptions(createFolders = true)))
        case Absent        => Kyo.unit
      result <- Abort.run[ConnectionFailed](SbtConnector.checkVersion(workspace))
    yield result
end SbtConnectorTest
