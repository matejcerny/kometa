package kometa.bsp

import kometa.CompileStatus
import kometa.Compiled
import kometa.FileDiagnostics
import kometa.LogLevel
import kometa.LogLine
import kometa.Platform
import kometa.ScalaSources
import kometa.TestStatus
import kometa.Tested
import kometa.bsp.Protocol.*
import kyo.*

/** A BSP connection after the handshake. */
final class BspClient private (
    handler: JsonRpcHandler,
    store: DiagnosticsStore,
    progress: ProgressListeners,
    originCount: AtomicLong,
    closed: Latch
):

  /** Waits until the connection ends, from either side. */
  def awaitClosed(using Frame): Unit < Async = closed.await

  def modules(using Frame): Chunk[Module] < (Async & Abort[JsonRpcError | Closed | UnsupportedBuildTarget]) =
    handler.call[Unit, BuildTargets]("workspace/buildTargets", ()).map(_.modules)

  def baseFolders(using Frame): Chunk[Path] < (Async & Abort[JsonRpcError | Closed]) =
    handler.call[Unit, BuildTargets]("workspace/buildTargets", ()).map(_.baseFolders)

  def sources(
      targets: Chunk[BuildTargetId]
  )(using Frame): Chunk[ModuleSources] < (Async & Abort[JsonRpcError | Closed]) =
    handler.call[SourcesParams, Sources]("buildTarget/sources", SourcesParams(targets)).map(_.items)

  /** The module holding `file`, among those of `platform` when given. */
  def moduleOf(file: Path, platform: Maybe[Platform])(using
      Frame
  ): Maybe[Module] < (Async & Abort[JsonRpcError | Closed | UnsupportedBuildTarget]) =
    for
      candidates <- modules.map(all => platform.fold(all)(wanted => all.filter(_.platform == wanted)))
      held <- sources(candidates.map(_.id))
    yield ModuleSources.moduleOf(file, candidates, held)

  /** Every module's sources but the sbt build's. */
  def scalaSources(using
      Frame
  ): Chunk[ScalaSources] < (Async & Abort[JsonRpcError | Closed | UnsupportedBuildTarget]) =
    for
      code <- modules.map(_.filterNot(_.isSbtBuild))
      held <- sources(code.map(_.id))
    yield ModuleSources.scalaSources(code, held)

  def outputPaths(targets: Chunk[BuildTargetId])(using Frame): Chunk[Path] < (Async & Abort[JsonRpcError | Closed]) =
    handler.call[OutputPathsParams, OutputPaths]("buildTarget/outputPaths", OutputPathsParams(targets)).map(_.paths)

  /** `onProgress` runs on the connection's reader, so it must not block. Success drops the targets' stored errors. */
  def compile(targets: Chunk[BuildTargetId], onProgress: CompileProgress => Unit < Async = _ => ())(using
      Frame
  ): Compiled < (Async & Abort[JsonRpcError | Closed]) =
    originCount.incrementAndGet.map: count =>
      val originId = s"kometa-$count"
      progress
        .listen(originId, targets, onProgress)(
          Abort.recover[JsonRpcInternalError](error => CompileStatus.Failed(BspClient.internalErrorMessage(error)))(
            handler
              .call[CompileParams, CompileResult]("buildTarget/compile", CompileParams(targets, originId))
              .map(result => BspClient.compileStatus(result.statusCode))
          )
        )
        .map(Compiled(_, _))

  /** sbt runs `testOnly` with each item's classes. `onLog` runs on the connection's reader, so it must not block. */
  def test(items: Chunk[TestClasses], onLog: LogLine => Unit < Async = _ => ())(using
      Frame
  ): Tested < (Async & Abort[JsonRpcError | Closed]) =
    originCount.incrementAndGet.map: count =>
      val originId = s"kometa-$count"
      val params = TestParams(items.map(_.target), originId, dataKind = "scala-test", ScalaTestParams(items))
      progress
        .listenTest(originId, onLog)(
          Abort.recover[JsonRpcInternalError](error => TestStatus.Rejected(BspClient.internalErrorMessage(error)))(
            handler
              .call[TestParams, TestResult]("buildTarget/test", params)
              .map(result => BspClient.testStatus(result.statusCode))
          )
        )
        .map(Tested(_, _))

  def diagnostics(using Frame): Chunk[FileDiagnostics] < Sync = store.snapshot

  def reload(using Frame): Unit < (Async & Abort[JsonRpcError | Closed]) =
    handler.call[Unit, Structure.Value]("workspace/reload", ()).unit

  def shutdown(using Frame): Unit < (Async & Abort[JsonRpcError | Closed]) =
    handler.call[Unit, Structure.Value]("build/shutdown", ()).andThen(handler.notify("build/exit", ()))

end BspClient

object BspClient:
  private val kometaVersion = "0.1.0-SNAPSHOT"

  // kyo RC7 prefixes a received -32603 message once per decode; sbt sends task failures as -32603.
  private val internalErrorPrefix = "^(Internal error during internal operation: )+".r

  // sbt 1.x colors the failed task's name when its terminal supports color; Scala 3 colors messages by default.
  private val colorCode = "\u001b\\[[0-9;]*m".r

  private[bsp] def uncolored(text: String): String = colorCode.replaceAllIn(text, "")

  def internalErrorMessage(error: JsonRpcInternalError): String =
    uncolored(internalErrorPrefix.replaceFirstIn(error.message, ""))

  /** A `build/logMessage` of `messageType` 1 error, 2 warning, 3 info or 4 log. */
  def logLine(messageType: Int, message: String): LogLine =
    val level = messageType match
      case 1 => LogLevel.Error
      case 2 => LogLevel.Warning
      case 3 => LogLevel.Info
      case _ => LogLevel.Log
    LogLine(level, uncolored(message))

  def init(transport: JsonRpcTransport, workspace: Path)(using
      Frame
  ): BspClient < (Async & Scope & Abort[JsonRpcError | Closed]) =
    val params = InitializeBuildParams(
      displayName = "kometa",
      version = kometaVersion,
      bspVersion = Protocol.bspVersion,
      rootUri = FileUri.fromPath(workspace),
      capabilities = BuildClientCapabilities(languageIds = List("scala", "java"))
    )
    for
      store <- DiagnosticsStore.init
      progress <- ProgressListeners.init
      originCount <- AtomicLong.init
      closed <- Latch.init(1)
      sending <- Meter.initMutex
      handler <- JsonRpcHandler.init(tap(transport, store, progress, closed, sending))
      _ <- handler.call[InitializeBuildParams, Structure.Value]("build/initialize", params)
      _ <- handler.notify("build/initialized", ())
    yield BspClient(handler, store, progress, originCount, closed)
  end init

  /** Handles diagnostics and progress in wire order, so the compile reply that follows can't overtake them.
    *
    * `JsonRpcHandler` completes a call on its reply but runs notification routes on another fiber.
    */
  private def tap(
      transport: JsonRpcTransport,
      store: DiagnosticsStore,
      progress: ProgressListeners,
      closed: Latch,
      sending: Meter
  ): JsonRpcTransport =
    new JsonRpcTransport:
      // One at a time, so the listeners see requests in wire order.
      def send(envelope: JsonRpcEnvelope)(using Frame): Unit < (Async & Abort[Closed | JsonRpcError]) =
        sending.run(store.sent(envelope).andThen(progress.sent(envelope)).andThen(transport.send(envelope)))
      def incoming(using Frame): Stream[JsonRpcEnvelope, Async & Abort[Closed]] =
        transport.incoming
          .map: received =>
            val envelope = NullResult.repair(received)
            store.record(envelope).andThen(progress.deliver(envelope)).andThen(envelope)
          .handle(Sync.ensure(closed.release)(_))
      def close(using Frame): Unit < Async = transport.close

  def compileStatus(statusCode: Int): CompileStatus = statusCode match
    case 1 => CompileStatus.Ok
    case 3 => CompileStatus.Cancelled
    case _ => CompileStatus.Error

  def testStatus(statusCode: Int): TestStatus = statusCode match
    case 1 => TestStatus.Passed
    case 3 => TestStatus.Cancelled
    case _ => TestStatus.Failed
end BspClient
