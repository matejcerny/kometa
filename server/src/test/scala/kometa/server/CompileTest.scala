package kometa.server

import kometa.bsp.BuildTargetId
import kometa.bsp.CompileStatus
import kometa.bsp.Compiled
import kometa.bsp.Diagnostic
import kometa.bsp.FileDiagnostics
import kometa.bsp.Module
import kometa.bsp.Platform
import kometa.bsp.Position
import kometa.bsp.Severity
import kyo.*
import kyo.McpHandler.ToolOutcome
import kyo.test.*

class CompileTest extends Test[Any]:
  private def module(name: String, platform: Platform = Platform.Jvm, isSbtBuild: Boolean = false): Module =
    Module(BuildTargetId(s"file:/work/#$name/Compile"), name, platform, scalaVersion = "3.9.0", isSbtBuild)

  private val core = module("core")
  private val coreJs = module("coreJS", Platform.Js)
  private val build = module("work-build", isSbtBuild = true)

  "named finds the module by name" in:
    assert(Compile.named(Chunk(core, coreJs), "coreJS") == Right(Chunk(coreJs)))

  "an unknown module name is an error listing the known names, sorted" in:
    val result = Compile.named(Chunk(coreJs, core), "app")
    assert(result == Left("Unknown module: app. Known: core, coreJS."), result.toString)

  "without a platform, every module but the sbt build" in:
    val result = Compile.ofPlatform(Chunk(core, coreJs, build), platform = Absent)
    assert(result == Right(Chunk(core, coreJs)), result.toString)

  "a platform keeps its modules, in any case" in:
    val result = Compile.ofPlatform(Chunk(core, coreJs, build), Present("js"))
    assert(result == Right(Chunk(coreJs)), result.toString)

  "an unknown platform is an error listing the known ones" in:
    val result = Compile.ofPlatform(Chunk(core), Present("wasm"))
    assert(result == Left("Unknown platform: wasm. Known: JVM, JS, Native."), result.toString)

  "a platform without modules is an error" in:
    val result = Compile.ofPlatform(Chunk(core, build), Present("native"))
    assert(result == Left("No Native modules."), result.toString)

  "the reply counts errors and warnings, then lists errors first, each by file and line, and drops hints" in:
    val diagnostics = Chunk(
      file("B.scala", warning(line = 0, "unused"), error(line = 7, "late"), error(line = 2, "early")),
      file("A.scala", warning(line = 3, "shadowed"), hint(line = 4, "consider"), error(line = 9, "boom"))
    )
    val outcome = Compile.reply(compiled(CompileStatus.Error), diagnostics, limit = 10, fullMessages = false)
    val expected =
      """Compilation failed: 3 errors, 2 warnings
        |/work/A.scala:10:1: error: boom
        |/work/B.scala:3:1: error: early
        |/work/B.scala:8:1: error: late
        |/work/A.scala:4:1: warning: shadowed
        |/work/B.scala:1:1: warning: unused""".stripMargin
    assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "errors fill the limit first, the summary naming what it shows" in:
    val diagnostics =
      Chunk(file("A.scala", warning(line = 0, "unused"), error(line = 1, "boom"), error(line = 2, "bang")))
    val onlyErrors = text(Compile.reply(compiled(CompileStatus.Error), diagnostics, limit = 1, fullMessages = false))
    val both = text(Compile.reply(compiled(CompileStatus.Error), diagnostics, limit = 3, fullMessages = false))
    val none = text(Compile.reply(compiled(CompileStatus.Error), diagnostics, limit = 0, fullMessages = false))
    val withWarning =
      Chunk(file("A.scala", warning(line = 0, "unused"), warning(line = 1, "shadowed"), error(line = 2, "boom")))
    val mixed = text(Compile.reply(compiled(CompileStatus.Error), withWarning, limit = 2, fullMessages = false))
    assert(
      onlyErrors == "Compilation failed: 2 errors, 1 warning (showing 1 error)\n/work/A.scala:2:1: error: boom" &&
        both.linesIterator.size == 4 && both.startsWith("Compilation failed: 2 errors, 1 warning\n") &&
        none == "Compilation failed: 2 errors, 1 warning (showing none)" &&
        mixed.startsWith("Compilation failed: 1 error, 2 warnings (showing 1 error, 1 warning)\n"),
      s"$onlyErrors\n$both\n$none\n$mixed"
    )

  "infos follow warnings, counted only when there are some" in:
    val diagnostics =
      Chunk(file("A.scala", info(line = 1, "deprecated"), hint(line = 2, "consider"), warning(line = 0, "unused")))
    val all = text(Compile.reply(compiled(CompileStatus.Ok), diagnostics, limit = 10, fullMessages = false))
    val limited = text(Compile.reply(compiled(CompileStatus.Ok), diagnostics, limit = 1, fullMessages = false))
    val expected =
      """Compiled: 0 errors, 1 warning, 1 info message
        |/work/A.scala:1:1: warning: unused
        |/work/A.scala:2:1: info: deprecated""".stripMargin
    assert(
      all == expected &&
        limited == "Compiled: 0 errors, 1 warning, 1 info message (showing 1 warning)\n/work/A.scala:1:1: warning: unused",
      s"$all\n$limited"
    )

  "errors sbt logged without a file come first, counted as errors" in:
    val failed = Compiled(
      CompileStatus.Failed("(core / Compile / compileIncremental) Compilation failed"),
      loggedErrors = Chunk("No warnings can be incurred under -Werror")
    )
    val diagnostics = Chunk(file("A.scala", warning(line = 1, "unused import")))
    val all = text(Compile.reply(failed, diagnostics, limit = 10, fullMessages = false))
    val limited = text(Compile.reply(failed, diagnostics, limit = 1, fullMessages = false))
    val expectedAll =
      """Compilation failed: 1 error, 1 warning
        |(core / Compile / compileIncremental) Compilation failed
        |error: No warnings can be incurred under -Werror
        |/work/A.scala:2:1: warning: unused import""".stripMargin
    val expectedLimited =
      """Compilation failed: 1 error, 1 warning (showing 1 error)
        |(core / Compile / compileIncremental) Compilation failed
        |error: No warnings can be incurred under -Werror""".stripMargin
    assert(all == expectedAll && limited == expectedLimited, s"$all\n$limited")

  "messages over 2,000 characters are cut unless fullMessages is set" in:
    val long = "x" * 3234
    val diagnostics = Chunk(file("A.scala", error(line = 0, long)))
    val cut = text(Compile.reply(compiled(CompileStatus.Error), diagnostics, limit = 10, fullMessages = false))
    val full = text(Compile.reply(compiled(CompileStatus.Error), diagnostics, limit = 10, fullMessages = true))
    assert(
      cut.endsWith(s"error: ${"x" * 2000}… (1,234 more characters)") && full.endsWith(s"error: $long"),
      s"$cut\n$full"
    )

  "sbt's message follows the summary when sbt failed the request" in:
    val status = CompileStatus.Failed("(Compile / compileIncremental) Compilation failed")
    val outcome =
      Compile.reply(compiled(status), Chunk(file("A.scala", error(line = 0, "boom"))), limit = 10, fullMessages = false)
    val expected =
      """Compilation failed: 1 error, 0 warnings
        |(Compile / compileIncremental) Compilation failed
        |/work/A.scala:1:1: error: boom""".stripMargin
    assert(text(outcome) == expected, text(outcome))

  "a successful compile with nothing stored says so" in:
    val outcome = Compile.reply(compiled(CompileStatus.Ok), Chunk.empty, limit = 10, fullMessages = false)
    assert(text(outcome) == "Compiled: 0 errors, 0 warnings", text(outcome))

  private def compiled(status: CompileStatus): Compiled = Compiled(status, loggedErrors = Chunk.empty)

  private def file(name: String, diagnostics: Diagnostic*): FileDiagnostics =
    FileDiagnostics(BuildTargetId("file:/work/#core/Compile"), s"file:///work/$name", Chunk.from(diagnostics))

  private def error(line: Int, message: String): Diagnostic = diagnostic(line, Severity.Error, message)

  private def warning(line: Int, message: String): Diagnostic = diagnostic(line, Severity.Warning, message)

  private def info(line: Int, message: String): Diagnostic = diagnostic(line, Severity.Information, message)

  private def hint(line: Int, message: String): Diagnostic = diagnostic(line, Severity.Hint, message)

  private def diagnostic(line: Int, severity: Severity, message: String): Diagnostic =
    Diagnostic(Position(line, 0), Position(line, 1), severity, message)

  private def text(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString
end CompileTest
