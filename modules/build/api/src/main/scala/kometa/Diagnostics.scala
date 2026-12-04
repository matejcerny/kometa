package kometa

import kyo.*

enum CompileStatus derives CanEqual:
  case Ok, Error, Cancelled

  /** sbt failed the request; sbt 1.x reports compile errors this way. */
  case Failed(message: String)

/** `loggedErrors` are the errors sbt logged without a file, such as `-Werror` failing on warnings. */
final case class Compiled(status: CompileStatus, loggedErrors: Chunk[String]) derives CanEqual

enum Severity derives CanEqual:
  case Error, Warning, Information, Hint

/** Zero-based, as in BSP. */
final case class Position(line: Int, character: Int) derives CanEqual

final case class Diagnostic(start: Position, end: Position, severity: Severity, message: String) derives CanEqual

enum TestStatus derives CanEqual:
  case Passed, Failed, Cancelled

  /** sbt failed the request. */
  case Rejected(message: String)

/** `log` is every line sbt logged before the reply. */
final case class Tested(status: TestStatus, log: Chunk[LogLine]) derives CanEqual

enum LogLevel derives CanEqual:
  case Error, Warning, Info, Log

final case class LogLine(level: LogLevel, message: String) derives CanEqual

/** `target` is the URI of the sbt build target that published them. */
final case class FileDiagnostics(target: String, fileUri: String, diagnostics: Chunk[Diagnostic]) derives CanEqual
