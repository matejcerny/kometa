package kometa.bsp

import kometa.CompileStatus
import kometa.Compiled
import kometa.FileDiagnostics
import kometa.Platform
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
    handler
      .call[Unit, WorkspaceBuildTargetsResult]("workspace/buildTargets", ())
      .map(result => Kyo.foreach(result.targets)(BspClient.toModule))

  def baseFolders(using Frame): Chunk[Path] < (Async & Abort[JsonRpcError | Closed]) =
    handler
      .call[Unit, WorkspaceBuildTargetsResult]("workspace/buildTargets", ())
      .map(_.targets.flatMap(_.baseDirectory.flatMap(FileUri.toPath).toChunk))

  def sources(
      targets: Chunk[BuildTargetId]
  )(using Frame): Chunk[ModuleSources] < (Async & Abort[JsonRpcError | Closed]) =
    handler
      .call[SourcesParams, SourcesResult]("buildTarget/sources", SourcesParams(targets))
      .map:
        _.items.map: item =>
          ModuleSources(
            item.target,
            item.sources.flatMap: source =>
              FileUri
                .toPath(source.uri)
                .map(path => SourceEntry(path, isDirectory = source.kind == 2, generated = source.generated))
                .toChunk
          )

  /** sbt answers each target's `target` folder. */
  def outputPaths(targets: Chunk[BuildTargetId])(using Frame): Chunk[Path] < (Async & Abort[JsonRpcError | Closed]) =
    handler
      .call[OutputPathsParams, OutputPathsResult]("buildTarget/outputPaths", OutputPathsParams(targets))
      .map(_.items.flatMap(_.outputPaths.flatMap(item => FileUri.toPath(item.uri).toChunk)))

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

  private[bsp] def compileStatus(statusCode: Int): CompileStatus = statusCode match
    case 1 => CompileStatus.Ok
    case 3 => CompileStatus.Cancelled
    case _ => CompileStatus.Error

  private def testStatus(statusCode: Int): TestStatus = statusCode match
    case 1 => TestStatus.Passed
    case 3 => TestStatus.Cancelled
    case _ => TestStatus.Failed

  private def toModule(target: BuildTarget)(using Frame): Module < Abort[UnsupportedBuildTarget] =
    def unsupported(reason: String): UnsupportedBuildTarget = UnsupportedBuildTarget(target.id, reason)
    def decode[A: Schema](data: Structure.Value): A < Abort[UnsupportedBuildTarget] =
      Abort.get(Structure.decode[A](data).mapFailure(error => unsupported(error.getMessage)))
    def module(scala: ScalaBuildTarget, isSbtBuild: Boolean): Module < Abort[UnsupportedBuildTarget] =
      platform(scala.platform).map: platform =>
        val name = target.displayName.getOrElse(target.id.uri)
        Module(target.id, name, platform, scala.scalaVersion, isSbtBuild, isTest = target.tags.contains("test"))
    def platform(code: Int): Platform < Abort[UnsupportedBuildTarget] = code match
      // sbt reports every target as JVM.
      case 1 => Module.project(target.id).flatMap(Platform.fromSuffix).getOrElse(Platform.Jvm)
      case 2 => Platform.Js
      case 3 => Platform.Native
      case _ => Abort.fail(unsupported(s"unknown platform $code"))

    (target.dataKind, target.data) match
      case (Present("scala"), Present(data)) =>
        decode[ScalaBuildTarget](data).map(scala => module(scala, isSbtBuild = false))
      case (Present("sbt"), Present(data)) =>
        decode[SbtBuildTarget](data).map(sbt => module(sbt.scalaBuildTarget, isSbtBuild = true))
      case (dataKind, _) => Abort.fail(unsupported(s"no Scala data, dataKind $dataKind"))
  end toModule
end BspClient
