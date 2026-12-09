package kometa.sbt

import kometa.domain.{ Diagnostic, FileDiagnostics, FileUri, Severity }
import kometa.sbt.DiagnosticsStore.*
import kometa.sbt.domain.{ BuildTargetId, Diagnostic as WireDiagnostic, PublishDiagnosticsParams }
import kyo.*

/** The last diagnostics sbt published, per build target and file. */
final class DiagnosticsStore private (entries: AtomicRef[Map[Key, Chunk[Diagnostic]]]):

  def snapshot(using Frame): Chunk[FileDiagnostics] < Sync =
    entries.get.map: current =>
      Chunk.from:
        current.collect:
          case ((target, fileUri), diagnostics) if diagnostics.nonEmpty =>
            FileDiagnostics(target.uri, fileUri, diagnostics)

  def clear(using Frame): Unit < Sync = entries.set(Map.empty)

  /** Stores a `build/publishDiagnostics`; ignores other envelopes. */
  def record(envelope: JsonRpcEnvelope)(using Frame): Unit < Sync =
    envelope match
      case JsonRpcNotification("build/publishDiagnostics", Present(params), _) =>
        Structure.decode[PublishDiagnosticsParams](params) match
          case Result.Success(decoded) => entries.updateAndGet(publish(_, decoded)).unit
          case _                       => ()
      case _ => ()
end DiagnosticsStore

object DiagnosticsStore:
  private type Key = (BuildTargetId, FileUri)

  def init(using Frame): DiagnosticsStore < Sync =
    AtomicRef.init(Map.empty[Key, Chunk[Diagnostic]]).map(DiagnosticsStore(_))

  private def publish(
      entries: Map[Key, Chunk[Diagnostic]],
      params: PublishDiagnosticsParams
  ): Map[Key, Chunk[Diagnostic]] =
    val key = (params.buildTarget, params.textDocument.uri)
    val published = params.diagnostics.map(toDiagnostic)
    if params.reset then entries.updated(key, published)
    else entries.updated(key, entries.getOrElse(key, Chunk.empty) ++ published)

  private def toDiagnostic(wire: WireDiagnostic): Diagnostic =
    // LSP leaves a missing severity to the client.
    val severity = wire.severity match
      case Present(2) => Severity.Warning
      case Present(3) => Severity.Information
      case Present(4) => Severity.Hint
      case _          => Severity.Error
    Diagnostic(wire.range.start, wire.range.end, severity, Colors.strip(wire.message))
end DiagnosticsStore
