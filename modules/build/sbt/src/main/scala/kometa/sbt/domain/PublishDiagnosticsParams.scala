package kometa.sbt.domain

import kyo.*

private[sbt] final case class PublishDiagnosticsParams(
    textDocument: TextDocumentIdentifier,
    buildTarget: BuildTargetId,
    diagnostics: Chunk[Diagnostic],
    reset: Boolean
) derives Schema
