package kometa.bsp

import kometa.bsp.DiagnosticsStore.*
import kometa.bsp.Protocol.PublishDiagnosticsParams
import kyo.*

/** The last diagnostics sbt published, per build target and file. */
final class DiagnosticsStore private (entries: AtomicRef[Map[Key, Entry]]):

  def snapshot(using Frame): Chunk[FileDiagnostics] < Sync =
    entries.get.map(current =>
      Chunk.from(current.collect {
        case ((target, fileUri), entry) if entry.diagnostics.nonEmpty =>
          FileDiagnostics(target, fileUri, entry.diagnostics)
      })
    )

  private[bsp] def record(envelope: JsonRpcEnvelope)(using Frame): Unit < Sync =
    envelope match
      case JsonRpcNotification("build/publishDiagnostics", Present(params), _) =>
        Structure.decode[PublishDiagnosticsParams](params) match
          case Result.Success(decoded) => entries.updateAndGet(publish(_, decoded)).unit
          case _                       => ()
      case _ => ()

end DiagnosticsStore

object DiagnosticsStore:
  private type Key = (BuildTargetId, String)

  /** `resetOriginId`: the compile that last reset this file. */
  final private case class Entry(diagnostics: Chunk[Diagnostic], resetOriginId: Maybe[String])

  def init(using Frame): DiagnosticsStore < Sync =
    AtomicRef.init(Map.empty[Key, Entry]).map(DiagnosticsStore(_))

  // Overlapping compiles each publish a full stream; the one that reset the file last wins.
  private def publish(entries: Map[Key, Entry], params: PublishDiagnosticsParams): Map[Key, Entry] =
    val key = (params.buildTarget, params.textDocument.uri)
    val published = params.diagnostics.map(toDiagnostic)
    val previous = entries.getOrElse(key, Entry(Chunk.empty, resetOriginId = Absent))
    val fromOtherCompile = (params.originId, previous.resetOriginId) match
      case (Present(originId), Present(resetOriginId)) => originId != resetOriginId
      case _                                           => false
    if params.reset then entries.updated(key, Entry(published, params.originId))
    else if fromOtherCompile then entries
    else entries.updated(key, previous.copy(diagnostics = previous.diagnostics ++ published))

  private def toDiagnostic(wire: Protocol.Diagnostic): Diagnostic =
    // LSP leaves a missing severity to the client.
    val severity = wire.severity match
      case Present(2) => Severity.Warning
      case Present(3) => Severity.Information
      case Present(4) => Severity.Hint
      case _          => Severity.Error
    Diagnostic(wire.range.start, wire.range.end, severity, wire.message)
end DiagnosticsStore
