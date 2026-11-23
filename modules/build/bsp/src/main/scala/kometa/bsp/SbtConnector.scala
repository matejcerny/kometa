package kometa.bsp

import java.io.IOException
import kyo.*

/** Starts or joins the workspace's sbt server, then connects over the command in `.bsp/sbt.json`. */
object SbtConnector:
  private val sbtVersion = """(?m)^\s*sbt\.version\s*=\s*(\d+)\.(\d+)""".r

  private final case class ConnectionDetails(argv: Chunk[String]) derives Schema

  /** Generates `.bsp/sbt.json` first when it is missing. */
  def connect(workspace: Path)(using Frame): JsonRpcTransport < (Async & Scope & Abort[ConnectionFailed]) =
    for
      _ <- checkVersion(workspace)
      _ <- bootServer(workspace)
      argv <- bspCommand(workspace)
      process <- launchFailed(argv)(Command(argv*).cwd(workspace).pipeStdin.spawn)
      // sbt blocks once a full stderr pipe stops being read.
      _ <- Fiber.init(Scope.run(process.stderr.discard))
      transport <- JsonRpcTransport.fromWire(wire(process), JsonRpcFramer.contentLength)
    yield transport

  private def bspCommand(workspace: Path)(using Frame): Chunk[String] < (Async & Abort[ConnectionFailed]) =
    val file = workspace / ".bsp" / "sbt.json"
    for
      exists <- readFile(file.exists)
      _ <- if exists then Kyo.unit else runSbt(workspace, Chunk("sbt", "--client", "bspConfig"))
      json <- readFile(file.read)
      details <- Abort.get(
        Json.decode[ConnectionDetails](json).mapFailure(error => ConnectionFailed(s"$file: ${error.getMessage}"))
      )
    yield details.argv

  /** `sbt -bsp` feeds our frames to a booting server's load-failure prompt, so the server must be up first. */
  private def bootServer(workspace: Path)(using Frame): Unit < (Async & Abort[ConnectionFailed]) =
    Abort.recover[ConnectionFailed](clientFailure =>
      // The thin client can exit before relaying the load error; batch sbt prints it.
      runSbt(workspace, Chunk("sbt", "about")).andThen(Abort.fail(clientFailure))
    )(runSbt(workspace, Chunk("sbt", "--client", "about")))

  private def runSbt(workspace: Path, argv: Chunk[String])(using Frame): Unit < (Async & Abort[ConnectionFailed]) =
    for
      // Empty stdin: sbt must not read Kometa's stdin, the MCP channel.
      (output, exitCode) <- launchFailed(argv)(
        Command(argv*).cwd(workspace).stdin("").redirectErrorStream(true).textWithExitCode
      )
      _ <-
        if exitCode.isSuccess then Kyo.unit
        else Abort.fail(ConnectionFailed(s"`${argv.mkString(" ")}` failed with exit code ${exitCode.toInt}:\n$output"))
    yield ()

  private[bsp] def checkVersion(workspace: Path)(using Frame): Unit < (Sync & Abort[ConnectionFailed]) =
    val properties = workspace / "project" / "build.properties"
    readFile(properties.exists).map(exists =>
      if !exists then Kyo.unit
      else
        readFile(properties.read).map(text =>
          sbtVersion.findFirstMatchIn(text) match
            case Some(version) if supportsBsp(version.group(1).toInt, version.group(2).toInt) => Kyo.unit
            case Some(version)                                                                =>
              Abort.fail(ConnectionFailed(s"sbt ${version.group(1)}.${version.group(2)} has no BSP; use sbt 1.4+"))
            case None => Kyo.unit
        )
    )

  private def supportsBsp(major: Int, minor: Int): Boolean = major > 1 || (major == 1 && minor >= 4)

  private def readFile[A](program: A < PathRead)(using Frame): A < (Sync & Abort[ConnectionFailed]) =
    Abort.recover[FileSystemException](error => Abort.fail(ConnectionFailed(error.getMessage)))(
      Path.runReadOnly(program)
    )

  private def launchFailed[A, S](argv: Chunk[String])(program: A < (S & Abort[CommandException]))(using
      Frame
  ): A < (S & Abort[ConnectionFailed]) =
    Abort.recover[CommandException](error =>
      Abort.fail(ConnectionFailed(s"Could not run `${argv.mkString(" ")}`: ${error.getMessage}"))
    )(program)

  private[bsp] def wire(process: Process)(using Frame): JsonRpcWireTransport =
    new JsonRpcWireTransport:
      def send(bytes: Chunk[Byte])(using Frame): Unit < (Async & Abort[Closed]) =
        Abort.recover[IOException](error => Abort.fail(Closed("sbt", summon[Frame], error.getMessage)))(
          Abort.catching[IOException](Sync.Unsafe.defer {
            // One write per frame: the stream's lock keeps concurrent frames whole.
            process.unsafe.stdinJava.write(bytes.toArray)
            process.unsafe.stdinJava.flush()
          })
        )

      def incoming(using Frame): Stream[Chunk[Byte], Async & Abort[Closed]] =
        process.stdout.mapChunk(chunk => Chunk(chunk)).handle(Scope.run)

      def close(using Frame): Unit < Async =
        Abort.run[IOException](Abort.catching[IOException](Sync.Unsafe.defer(process.unsafe.stdinJava.close()))).unit
end SbtConnector
