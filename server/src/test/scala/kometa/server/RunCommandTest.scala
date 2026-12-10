package kometa.server

import kometa.domain.{
  ColumnIndex,
  CommandStatus,
  Diagnostic,
  FileDiagnostics,
  FileUri,
  LineIndex,
  Position,
  Ran,
  Severity
}
import kyo.*
import kyo.McpHandler.ToolOutcome
import kyo.test.*

class RunCommandTest extends Test[Any]:
  "refuses the commands that would stop sbt, each by name" in:
    val refused = Chunk("exit", "shutdown", "reboot", "reboot full").map(RunCommand.refusal)
    val expected =
      Chunk("exit", "shutdown", "reboot", "reboot").map(name => Present(s"$name would stop the workspace's sbt."))
    assert(refused == expected, refused.toString)

  "refuses the commands that would change the user's session" in:
    val refused = Chunk("""set scalacOptions += "-Werror"""", "session save").map(RunCommand.refusal)
    val expected =
      Chunk("set", "session").map(name => Present(s"$name would change the sbt session, which the user shares."))
    assert(refused == expected, refused.toString)

  "refuses reload, pointing at import-build" in:
    val refused = Chunk("reload", "reload plugins").map(RunCommand.refusal)
    assert(refused == Chunk.fill(2)(Present("reload: use import-build instead.")), refused.toString)

  "refuses watch mode, with or without a space after the tilde" in:
    val refused = Chunk("~compile", "~ lib/test").map(RunCommand.refusal)
    val expected =
      Chunk(Present("~compile: watch mode never finishes."), Present("~ lib/test: watch mode never finishes."))
    assert(refused == expected, refused.toString)

  "refuses a command line when any of its commands is refused" in:
    val refused = Chunk("lib/compile; exit", ";clean ;~compile").map(RunCommand.refusal)
    val expected =
      Chunk(Present("exit would stop the workspace's sbt."), Present("~compile: watch mode never finishes."))
    assert(refused == expected, refused.toString)

  "runs other commands, and commands only named like a refused one" in:
    val refused = Chunk("validate", "lib/doc; lib/package", "settings", "exitCode").map(RunCommand.refusal)
    assert(refused.forall(_.isEmpty), refused.toString)

  "refuses a command line without a command" in:
    val refused = Chunk("", " ; ;").map(RunCommand.refusal)
    assert(refused == Chunk.fill(2)(Present("No command given.")), refused.toString)

  "a finished command shows its counts and the errors sbt logged" in:
    val ran = Ran(CommandStatus.Finished, loggedErrors = Chunk("Own error"))
    val diagnostics = Chunk(file(warning(line = 2, "unused")))
    val text = textOf(RunCommand.reply(ran, diagnostics, limit = 10, fullMessages = false))
    val expected =
      """Command finished: 1 error, 1 warning
        |error: Own error
        |/work/A.scala:3:1: warning: unused""".stripMargin
    assert(text == expected, text)

  "a failed command shows sbt's message after the summary, then up to limit messages, errors first" in:
    val ran = Ran(CommandStatus.Failed("(lib / Compile / compileIncremental) Compilation failed"), Chunk.empty)
    val diagnostics = Chunk(file(warning(line = 0, "unused"), error(line = 4, "boom")))
    val text = textOf(RunCommand.reply(ran, diagnostics, limit = 1, fullMessages = false))
    val expected =
      """Command failed: 1 error, 1 warning (showing 1 error)
        |(lib / Compile / compileIncremental) Compilation failed
        |/work/A.scala:5:1: error: boom""".stripMargin
    assert(text == expected, text)

  "a rejected command says so" in:
    val ran = Ran(CommandStatus.Rejected, loggedErrors = Chunk.empty)
    val outcome = RunCommand.reply(ran, Chunk.empty, limit = 10, fullMessages = false)
    val expected = "Command rejected: 0 errors, 0 warnings\nsbt rejected it, as it does an unknown command."
    assert(!outcome.isError && textOf(outcome) == expected, textOf(outcome))

  private def file(diagnostics: Diagnostic*): FileDiagnostics =
    FileDiagnostics("file:/work/#lib/Compile", FileUri("file:///work/A.scala"), Chunk.from(diagnostics))

  private def error(line: Int, message: String): Diagnostic = diagnostic(line, Severity.Error, message)

  private def warning(line: Int, message: String): Diagnostic = diagnostic(line, Severity.Warning, message)

  private def diagnostic(line: Int, severity: Severity, message: String): Diagnostic =
    Diagnostic(Position(LineIndex(line), ColumnIndex(0)), Position(LineIndex(line), ColumnIndex(1)), severity, message)

  private def textOf(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString
end RunCommandTest
