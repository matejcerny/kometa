package kometa.bsp

import kometa.CompileStatus
import kometa.Diagnostic
import kometa.FileDiagnostics
import kometa.Severity
import kometa.bsp.DiagnosticsStore.*
import kometa.bsp.Protocol.CompileParams
import kometa.bsp.Protocol.CompileResult
import kometa.bsp.Protocol.PublishDiagnosticsParams
import kyo.*

/** The last diagnostics sbt published, per build target and file. `compiles` maps a compile request's ID to its
  * targets.
  */
final class DiagnosticsStore private (
    entries: AtomicRef[Map[Key, Chunk[Diagnostic]]],
    compiles: AtomicRef[Map[JsonRpcId, Chunk[BuildTargetId]]]
):

  def snapshot(using Frame): Chunk[FileDiagnostics] < Sync =
    entries.get.map: current =>
      Chunk.from:
        current.collect:
          case ((target, fileUri), diagnostics) if diagnostics.nonEmpty =>
            FileDiagnostics(target.uri, fileUri, diagnostics)

  /** Drops the errors stored for `targets`, keeping their warnings. */
  private[bsp] def clearErrors(targets: Chunk[BuildTargetId])(using Frame): Unit < Sync =
    val cleared = targets.toSet
    entries
      .updateAndGet(_.transform: (key, diagnostics) =>
        if cleared.contains(key(0)) then diagnostics.filterNot(_.severity == Severity.Error) else diagnostics)
      .unit

  /** Call on each outgoing envelope before it's sent, so a compile's success clears errors in wire order. */
  private[bsp] def sent(envelope: JsonRpcEnvelope)(using Frame): Unit < Sync =
    envelope match
      case JsonRpcRequest(id, "buildTarget/compile", Present(params), _) =>
        Structure.decode[CompileParams](params) match
          case Result.Success(compile) => compiles.updateAndGet(_.updated(id, compile.targets)).unit
          case _                       => ()
      case _ => ()

  /** A successful compile's reply drops its targets' errors: sbt 2 sends a compile's diagnostics only to the client
    * that asked.
    */
  def record(envelope: JsonRpcEnvelope)(using Frame): Unit < Sync =
    envelope match
      case JsonRpcNotification("build/publishDiagnostics", Present(params), _) =>
        Structure.decode[PublishDiagnosticsParams](params) match
          case Result.Success(decoded) => entries.updateAndGet(publish(_, decoded)).unit
          case _                       => ()
      case JsonRpcResponse(id, result, _, _) =>
        compiles
          .getAndUpdate(_.removed(id))
          .map: requested =>
            (requested.get(id), result.map(Structure.decode[CompileResult](_))) match
              case (Some(targets), Present(Result.Success(compiled)))
                  if BspClient.compileStatus(compiled.statusCode) == CompileStatus.Ok =>
                clearErrors(targets)
              case _ => ()
      case _ => ()

end DiagnosticsStore

object DiagnosticsStore:
  private type Key = (BuildTargetId, String)

  def init(using Frame): DiagnosticsStore < Sync =
    for
      entries <- AtomicRef.init(Map.empty[Key, Chunk[Diagnostic]])
      compiles <- AtomicRef.init(Map.empty[JsonRpcId, Chunk[BuildTargetId]])
    yield DiagnosticsStore(entries, compiles)

  private def publish(
      entries: Map[Key, Chunk[Diagnostic]],
      params: PublishDiagnosticsParams
  ): Map[Key, Chunk[Diagnostic]] =
    val key = (params.buildTarget, params.textDocument.uri)
    val published = params.diagnostics.map(toDiagnostic)
    if params.reset then entries.updated(key, published)
    else entries.updated(key, entries.getOrElse(key, Chunk.empty) ++ published)

  private def toDiagnostic(wire: Protocol.Diagnostic): Diagnostic =
    // LSP leaves a missing severity to the client.
    val severity = wire.severity match
      case Present(2) => Severity.Warning
      case Present(3) => Severity.Information
      case Present(4) => Severity.Hint
      case _          => Severity.Error
    Diagnostic(wire.range.start, wire.range.end, severity, BspClient.uncolored(wire.message))
end DiagnosticsStore
