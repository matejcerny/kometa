package kometa.domain

import kyo.*

/** `target` is the URI of the sbt build target that published them. */
final case class FileDiagnostics(target: String, fileUri: FileUri, diagnostics: Chunk[Diagnostic]) derives CanEqual
