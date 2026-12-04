package kometa.bsp

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import kyo.*

/** Starts or joins the workspace's sbt server, then connects over the command in `.bsp/sbt.json`. */
object SbtConnector:
  private final case class ConnectionDetails(argv: Chunk[String]) derives Schema

  // Bounds what a long session keeps of sbt's output.
  private val outputLimit = 64 * 1024
  private val exitWait = 5.seconds

  /** Generates `.bsp/sbt.json` first when it is missing. */
  def connect(workspace: Path)(using
      Frame
  ): BspClient < (Async & Scope & Abort[JsonRpcError | Closed | ConnectionFailed]) =
    for
      _ <- SbtLauncher.start(workspace)
      argv <- bspCommand(workspace)
      process <- SbtLauncher.launchFailed(argv)(Command(argv*).cwd(workspace).pipeStdin.spawn)
      output <- AtomicRef.init(Chunk.empty[Byte])
      // sbt blocks once a full stderr pipe stops being read.
      stderr <- Fiber.init(Scope.run(process.stderr.foreachChunk(record(output, _))))
      transport <- JsonRpcTransport.fromWire(wire(process, record(output, _)), JsonRpcFramer.contentLength)
      client <- Abort.recover[Closed](closed => quit(argv, process, stderr, output, closed))(
        BspClient.init(transport, workspace)
      )
    yield client

  /** kyo replaces why the connection closed with its own `Closed`, so sbt's exit code and output say why. */
  private def quit(
      argv: Chunk[String],
      process: Process,
      stderr: Fiber[Unit, Any],
      output: AtomicRef[Chunk[Byte]],
      closed: Closed
  )(using Frame): Nothing < (Async & Abort[Closed | ConnectionFailed]) =
    for
      exitCode <- process.waitFor(exitWait)
      // Reads stderr to its end first.
      _ <- Async.timeout(exitWait)(stderr.getResult).handle(Abort.run[Timeout])
      bytes <- output.get
    yield Abort.fail[ConnectionFailed | Closed](exitCode match
      case Present(code) if !code.isSuccess => SbtLauncher.exitFailed(argv, code, String(bytes.toArray, UTF_8))
      case _                                => closed)

  private def record(output: AtomicRef[Chunk[Byte]], bytes: Chunk[Byte])(using Frame): Unit < Sync =
    output.updateAndGet(kept => kept.concat(bytes.take(outputLimit - kept.size))).unit

  private def bspCommand(workspace: Path)(using Frame): Chunk[String] < (Async & Abort[ConnectionFailed]) =
    val file = workspace / ".bsp" / "sbt.json"
    for
      exists <- SbtLauncher.readFile(file.exists)
      _ <- if exists then Kyo.unit else SbtLauncher.runSbt(workspace, Chunk("sbt", "--client", "bspConfig"))
      json <- SbtLauncher.readFile(file.read)
      details <- Abort.get(
        Json.decode[ConnectionDetails](json).mapFailure(error => ConnectionFailed(s"$file: ${error.getMessage}"))
      )
    yield details.argv

  /** `record` sees every stdout chunk before the framer does. */
  private[bsp] def wire(process: Process, record: Chunk[Byte] => Unit < Sync)(using Frame): JsonRpcWireTransport =
    new JsonRpcWireTransport:
      def send(bytes: Chunk[Byte])(using Frame): Unit < (Async & Abort[Closed]) =
        Abort.recover[IOException](error => Abort.fail(Closed("sbt", summon[Frame], error.getMessage)))(
          Abort.catching[IOException]:
            Sync.Unsafe.defer:
              // One write per frame: the stream's lock keeps concurrent frames whole.
              process.unsafe.stdinJava.write(bytes.toArray)
              process.unsafe.stdinJava.flush()
        )

      def incoming(using Frame): Stream[Chunk[Byte], Async & Abort[Closed]] =
        process.stdout.mapChunk(chunk => record(chunk).andThen(Chunk(chunk))).handle(Scope.run)

      def close(using Frame): Unit < Async =
        Abort.run[IOException](Abort.catching[IOException](Sync.Unsafe.defer(process.unsafe.stdinJava.close()))).unit
end SbtConnector
