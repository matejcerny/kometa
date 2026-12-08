package kometa.domain

final case class Diagnostic(start: Position, end: Position, severity: Severity, message: String) derives CanEqual
