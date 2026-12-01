package kometa.bsp

import kometa.bsp.Protocol.*
import kyo.*

/** A BSP connection after the handshake. */
final class BspClient private (
    handler: JsonRpcHandler,
    store: DiagnosticsStore,
    progress: ProgressListeners,
    compileCount: AtomicLong,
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

  /** `onProgress` runs on the connection's reader, so it must not block. Success drops the targets' stored errors. */
  def compile(targets: Chunk[BuildTargetId], onProgress: CompileProgress => Unit < Async = _ => ())(using
      Frame
  ): Compiled < (Async & Abort[JsonRpcError | Closed]) =
    compileCount.incrementAndGet.map: count =>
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

  private[bsp] def internalErrorMessage(error: JsonRpcInternalError): String =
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
      compileCount <- AtomicLong.init
      closed <- Latch.init(1)
      handler <- JsonRpcHandler.init(tap(transport, store, progress, closed))
      _ <- handler.call[InitializeBuildParams, Structure.Value]("build/initialize", params)
      _ <- handler.notify("build/initialized", ())
    yield BspClient(handler, store, progress, compileCount, closed)
  end init

  /** Handles diagnostics and progress in wire order, so the compile reply that follows can't overtake them.
    *
    * `JsonRpcHandler` completes a call on its reply but runs notification routes on another fiber.
    */
  private def tap(
      transport: JsonRpcTransport,
      store: DiagnosticsStore,
      progress: ProgressListeners,
      closed: Latch
  ): JsonRpcTransport =
    new JsonRpcTransport:
      def send(envelope: JsonRpcEnvelope)(using Frame): Unit < (Async & Abort[Closed | JsonRpcError]) =
        store.sent(envelope).andThen(progress.sent(envelope)).andThen(transport.send(envelope))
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

  /** Matches a target id's project part ending in a cross suffix, as in `#coreJS2_13/Compile`. */
  private val crossProjectId = """.*#[^/]*(JS|Native)(?:\d+(?:_\d+)*)?/[^/]*""".r

  private def toModule(target: BuildTarget)(using Frame): Module < Abort[UnsupportedBuildTarget] =
    def unsupported(reason: String): UnsupportedBuildTarget = UnsupportedBuildTarget(target.id, reason)
    def decode[A: Schema](data: Structure.Value): A < Abort[UnsupportedBuildTarget] =
      Abort.get(Structure.decode[A](data).mapFailure(error => unsupported(error.getMessage)))
    def module(scala: ScalaBuildTarget, isSbtBuild: Boolean): Module < Abort[UnsupportedBuildTarget] =
      platform(scala.platform).map: platform =>
        Module(target.id, target.displayName.getOrElse(target.id.uri), platform, scala.scalaVersion, isSbtBuild)
    def platform(code: Int): Platform < Abort[UnsupportedBuildTarget] = code match
      // sbt reports every target as JVM.
      case 1 =>
        target.id.uri match
          case crossProjectId("JS")     => Platform.Js
          case crossProjectId("Native") => Platform.Native
          case _                        => Platform.Jvm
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
