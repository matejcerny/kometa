package kometa.server

import kometa.domain.{ ClassName, LogLevel, LogLine, TestStatus, Tested }
import kometa.server.Test as TestTool
import kometa.server.domain.FailedTest
import kyo.*
import kyo.McpHandler.ToolOutcome
import kyo.test.*

class TestTest extends Test[Any]:
  "a passing run shows sbt's summary and no info lines" in:
    val log = Chunk(info("+ alpha passes"), info("Passed: Total 2, Failed 0, Errors 0, Passed 2"))
    val outcome = TestTool.reply(Tested(TestStatus.Passed, log), failures = Absent, limit = 10, fullMessages = false)
    val expected = "Tests passed\nPassed: Total 2, Failed 0, Errors 0, Passed 2"
    assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a failing run shows the summary, then the error lines without warnings or infos" in:
    val log = Chunk(
      error("alpha failed: boom"),
      info("+ beta passes"),
      warning("deprecated"),
      error("Failed: Total 2, Failed 1, Errors 0, Passed 1"),
      error("Failed tests:"),
      error("\tkometa.AlphaTest")
    )
    val outcome = TestTool.reply(Tested(TestStatus.Failed, log), failures = Absent, limit = 10, fullMessages = false)
    val expected =
      """Tests failed: 3 errors logged
        |Failed: Total 2, Failed 1, Errors 0, Passed 1
        |alpha failed: boom
        |Failed tests:
        |""".stripMargin + "\tkometa.AlphaTest"
    assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "sbt 2's lowercase summaries count as summaries, one per module" in:
    val log = Chunk(
      error("failed: total 4, failed 2, errors 0, passed 2, cached 2"),
      info("passed: total 1, failed 0, errors 0, passed 1, cached 0")
    )
    val outcome = TestTool.reply(Tested(TestStatus.Failed, log), failures = Absent, limit = 10, fullMessages = false)
    val expected =
      """Tests failed
        |failed: total 4, failed 2, errors 0, passed 2, cached 2
        |passed: total 1, failed 0, errors 0, passed 1, cached 0""".stripMargin
    assert(text(outcome) == expected, text(outcome))

  "error lines fill the limit, the header naming how many it shows" in:
    val log = Chunk(error("first"), error("second"), error("third"))
    val one = text(TestTool.reply(Tested(TestStatus.Failed, log), failures = Absent, limit = 1, fullMessages = false))
    val none = text(TestTool.reply(Tested(TestStatus.Failed, log), failures = Absent, limit = 0, fullMessages = false))
    assert(
      one == "Tests failed: 3 errors logged (showing 1 error)\nfirst" &&
        none == "Tests failed: 3 errors logged (showing none)",
      s"$one\n$none"
    )

  "error lines over 2,000 characters are cut unless fullMessages is set" in:
    val long = "x" * 3234
    val tested = Tested(TestStatus.Failed, Chunk(error(long)))
    val cut = text(TestTool.reply(tested, failures = Absent, limit = 10, fullMessages = false))
    val full = text(TestTool.reply(tested, failures = Absent, limit = 10, fullMessages = true))
    assert(cut.endsWith(s"\n${"x" * 2000}… (1,234 more characters)") && full.endsWith(s"\n$long"), s"$cut\n$full")

  "failed tests replace sbt's class lists and come before the other error lines" in:
    val log = Chunk(
      error("boom"),
      error("Failed: Total 2, Failed 1, Errors 0, Passed 1"),
      error("Failed tests:"),
      error("\tkometa.AlphaTest")
    )
    val failures = Chunk(FailedTest(ClassName("kometa.AlphaTest"), "fails", "java.lang.AssertionError: one is not two"))
    val outcome = TestTool.reply(Tested(TestStatus.Failed, log), Present(failures), limit = 10, fullMessages = false)
    val expected =
      """Tests failed: 1 failed test, 1 error logged
        |Failed: Total 2, Failed 1, Errors 0, Passed 1
        |kometa.AlphaTest > fails: java.lang.AssertionError: one is not two
        |boom""".stripMargin
    assert(text(outcome) == expected, text(outcome))

  "the limit shows failed tests first, the header counting both kinds" in:
    val log = Chunk(error("boom"), error("Failed tests:"), error("\tkometa.AlphaTest"))
    val failures = Chunk(
      FailedTest(ClassName("kometa.AlphaTest"), "first", "one"),
      FailedTest(ClassName("kometa.AlphaTest"), "second", "two")
    )
    val outcome = TestTool.reply(Tested(TestStatus.Failed, log), Present(failures), limit = 1, fullMessages = false)
    val expected = "Tests failed: 2 failed tests, 1 error logged (showing 1 failed test)\nkometa.AlphaTest > first: one"
    assert(text(outcome) == expected, text(outcome))

  "a request sbt rejected fails with sbt's message before the summaries" in:
    val log = Chunk(error("Failed: Total 1, Failed 1, Errors 0, Passed 0"))
    val tested = Tested(TestStatus.Rejected("(core / Test / testOnly) boom"), log)
    val outcome = TestTool.reply(tested, failures = Absent, limit = 10, fullMessages = false)
    val expected = "Tests failed\n(core / Test / testOnly) boom\nFailed: Total 1, Failed 1, Errors 0, Passed 0"
    assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a cancelled run says so" in:
    val outcome =
      TestTool.reply(Tested(TestStatus.Cancelled, Chunk.empty), failures = Absent, limit = 10, fullMessages = false)
    assert(text(outcome) == "Tests cancelled", text(outcome))

  private def error(message: String): LogLine = LogLine(LogLevel.Error, message)

  private def warning(message: String): LogLine = LogLine(LogLevel.Warning, message)

  private def info(message: String): LogLine = LogLine(LogLevel.Info, message)

  private def text(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString
end TestTest
