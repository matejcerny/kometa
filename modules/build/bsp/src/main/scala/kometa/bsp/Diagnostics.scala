package kometa.bsp

import kyo.*

enum CompileStatus derives CanEqual:
  case Ok, Error, Cancelled

  /** sbt failed the request; sbt 1.x reports compile errors this way. */
  case Failed(message: String)

/** `loggedErrors` are the errors sbt logged without a file, such as `-Werror` failing on warnings. */
final case class Compiled(status: CompileStatus, loggedErrors: Chunk[String]) derives CanEqual

enum TestStatus derives CanEqual:
  case Passed, Failed, Cancelled

  /** sbt failed the request. */
  case Rejected(message: String)

/** `log` is every line sbt logged before the reply. */
final case class Tested(status: TestStatus, log: Chunk[LogLine]) derives CanEqual

/** BSP's `ScalaTestClassesItem`: the test classes to run in `target`, `*` for all. */
final case class TestClasses(target: BuildTargetId, classes: Chunk[String]) derives Schema, CanEqual

enum LogLevel derives CanEqual:
  case Error, Warning, Info, Log

final case class LogLine(level: LogLevel, message: String) derives CanEqual

/** A `build/taskStart`, `build/taskProgress` or `build/taskFinish` of a compile. */
enum CompileProgress derives CanEqual:
  case Started(taskId: String, message: Maybe[String])
  case Progressed(taskId: String, message: Maybe[String], progress: Maybe[Long], total: Maybe[Long])
  case Finished(taskId: String, message: Maybe[String])

  def message: Maybe[String]

enum Severity derives CanEqual:
  case Error, Warning, Information, Hint

/** Zero-based, as in BSP. */
final case class Position(line: Int, character: Int) derives Schema, CanEqual

final case class Diagnostic(start: Position, end: Position, severity: Severity, message: String) derives CanEqual

final case class FileDiagnostics(target: BuildTargetId, fileUri: String, diagnostics: Chunk[Diagnostic])
    derives CanEqual
