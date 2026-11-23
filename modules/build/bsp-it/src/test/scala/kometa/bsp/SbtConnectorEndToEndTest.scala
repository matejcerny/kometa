package kometa.bsp

import kyo.*
import kyo.test.*

class Sbt1ConnectorEndToEndTest extends SbtConnectorEndToEndTest("1.12.9")

class Sbt2ConnectorEndToEndTest extends SbtConnectorEndToEndTest("2.1.0")

/** Runs against a real sbt: slow, and needs `sbt` on the `PATH`. */
abstract class SbtConnectorEndToEndTest(sbtVersion: String) extends Test[Any]:
  // Each test boots its own sbt server.
  override def config: RunConfig = super.config.sequential

  "a broken .bsp/sbt.json fails the connect, naming the file".timeout(5.minutes) in:
    for
      workspace <- runningSbt
      file = workspace / ".bsp" / "sbt.json"
      _ <- write(file, "not json")
      result <- connect(workspace)
    yield assert(result.failure.exists(_.message.startsWith(file.toString)), result.toString)

  "a .bsp/sbt.json pointing at a missing binary fails the connect".timeout(5.minutes) in:
    val connectionFile =
      """{"name":"sbt","version":"1.12.9","bspVersion":"2.1.0","languages":["scala"],"argv":["/missing/sbt","-bsp"]}"""
    for
      workspace <- runningSbt
      _ <- write(workspace / ".bsp" / "sbt.json", connectionFile)
      result <- connect(workspace)
    yield assert(result.failure.exists(_.message.startsWith("Could not run `/missing/sbt -bsp`")), result.toString)

  // An sbt runner older than sbt 2 fails `sbt bsp` this way.
  "a BSP command that quits during the handshake fails the connect with its exit code and output".timeout(5.minutes) in:
    val command = "echo 'Not a valid command: bsp'; echo 'on stderr' >&2; exit 1"
    val connectionFile =
      s"""{"name":"sbt","version":"2.1.0","bspVersion":"2.1.0","languages":["scala"],"argv":["sh","-c","$command"]}"""
    for
      workspace <- runningSbt
      _ <- write(workspace / ".bsp" / "sbt.json", connectionFile)
      result <- connect(workspace)
      lines = result.failure.map(_.message.split('\n').toList)
    yield
      assert(lines.map(_.head) == Present(s"`sh -c $command` failed with exit code 1:"), result.toString)
      // stdout and stderr are read concurrently.
      assert(lines.map(_.tail.toSet) == Present(Set("Not a valid command: bsp", "on stderr")), result.toString)

  private def connect(workspace: Path)(using Frame): Result[ConnectionFailed, BspClient] < (Async & Scope) =
    BspConnection.init(SbtConnector.connect(workspace)).map(connection => Abort.run(connection.client))

  /** A fresh project with its sbt server up; sbt rewrites `.bsp/sbt.json` only when it boots. */
  private def runningSbt(using Frame): Path < (Async & Scope & Abort[FileSystemException | CommandException]) =
    for
      workspace <- Path.run(Path.tempDir("kometa-sbt"))
      _ <- write(workspace / "project" / "build.properties", s"sbt.version=$sbtVersion\n")
      _ <- write(workspace / "build.sbt", "scalaVersion := \"3.9.0\"\n")
      _ <- Scope.ensure(Abort.run(sbtClient(workspace, "shutdown")).unit)
      _ <- sbtClient(workspace, "about")
    yield workspace

  private def sbtClient(workspace: Path, command: String)(using Frame): Unit < (Async & Abort[CommandException]) =
    Command("sbt", "--client", command).cwd(workspace).stdin("").waitFor.unit

  private def write(file: Path, text: String)(using Frame): Unit < (Sync & Abort[FileSystemException]) =
    Path.run(file.write(text, Path.WriteOptions(createFolders = true)))
end SbtConnectorEndToEndTest
