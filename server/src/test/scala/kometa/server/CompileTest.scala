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
  private def module(
      name: String,
      platform: Platform = Platform.Jvm,
      isSbtBuild: Boolean = false,
      target: Maybe[String] = Absent
  ): Module =
    val id = BuildTargetId(s"file:/work/#${target.getOrElse(s"$name/Compile")}")
    Module(id, name, platform, scalaVersion = "3.9.0", isSbtBuild)

  private val core = module("core")
  private val coreJs = module("coreJS", Platform.Js)
  private val coreJvm = module("coreJVM")
  private val coreNative = module("coreNative", Platform.Native)
  private val build = module("work-build", isSbtBuild = true)

  "a request takes each scope's fields and the platform, in any case" in:
    val file = Compile.request(Compile.Input(scope = "file", path = Present("A.scala")))
    val named = Compile.request(
      Compile.Input(scope = "module", workspace = Present("work"), module = Present("core"), platform = Present("js"))
    )
    val all = Compile.request(Compile.Input(scope = "all", workspace = Present("work"), platform = Present("NATIVE")))
    assert(
      file == Right(Compile.Request(Compile.Target.File("A.scala"), platform = Absent)) &&
        named == Right(Compile.Request(Compile.Target.Named("work", "core"), Present(Platform.Js))) &&
        all == Right(Compile.Request(Compile.Target.All("work"), Present(Platform.Native))),
      s"$file\n$named\n$all"
    )

  "a field the scope needs but is missing is an error naming it" in:
    val file = Compile.request(Compile.Input(scope = "file"))
    val named = Compile.request(Compile.Input(scope = "module", workspace = Present("work")))
    val all = Compile.request(Compile.Input(scope = "all"))
    assert(
      file == Left("Scope file needs path.") && named == Left("Scope module needs module.") &&
        all == Left("Scope all needs workspace."),
      s"$file\n$named\n$all"
    )

  "a field the scope doesn't take is an error naming it" in:
    val file = Compile.request(Compile.Input(scope = "file", path = Present("A.scala"), module = Present("core")))
    val named = Compile.request(
      Compile.Input(scope = "module", path = Present("A.scala"), workspace = Present("work"), module = Present("core"))
    )
    val all = Compile.request(
      Compile.Input(scope = "all", path = Present("A.scala"), workspace = Present("work"), module = Present("core"))
    )
    assert(
      file == Left("Scope file takes no module.") && named == Left("Scope module takes no path.") &&
        all == Left("Scope all takes no path or module."),
      s"$file\n$named\n$all"
    )

  "an unknown scope is an error listing the known ones" in:
    val result = Compile.request(Compile.Input(scope = "everything"))
    assert(result == Left("Unknown scope: everything. Known: file, module, all."), result.toString)

  "an unknown platform is an error listing the known ones" in:
    val result = Compile.request(Compile.Input(scope = "all", workspace = Present("work"), platform = Present("wasm")))
    assert(result == Left("Unknown platform: wasm. Known: JVM, JS, Native."), result.toString)

  "named finds the module by name" in:
    assert(Compile.named(Chunk(core, coreJs), "coreJS", platform = Absent) == Right(Chunk(coreJs)))

  "an unknown module name is an error listing the known names, sorted" in:
    val result = Compile.named(Chunk(coreJs, core), "app", platform = Absent)
    assert(result == Left("Unknown module: app. Known: core, coreJS."), result.toString)

  "with a platform, a module of that platform is found by its name" in:
    val js = Compile.named(Chunk(core, coreJs), "coreJS", Present(Platform.Js))
    val suffixedJvm = Compile.named(Chunk(coreJvm, coreJs), "coreJVM", Present(Platform.Jvm))
    val unsuffixedJvm = Compile.named(Chunk(core, coreJs), "core", Present(Platform.Jvm))
    assert(
      js == Right(Chunk(coreJs)) && suffixedJvm == Right(Chunk(coreJvm)) && unsuffixedJvm == Right(Chunk(core)),
      s"$js\n$suffixedJvm\n$unsuffixedJvm"
    )

  "with a platform, a name with another platform's suffix is rejected" in:
    val crossProject = Chunk(coreJvm, coreJs, coreNative)
    val jvm = Compile.named(crossProject, "coreJVM", Present(Platform.Js))
    val js = Compile.named(crossProject, "coreJS", Present(Platform.Jvm))
    val native = Compile.named(crossProject, "coreNative", Present(Platform.Js))
    assert(
      jvm == Left("coreJVM names a JVM module, not JS. JS modules: coreJS.") &&
        js == Left("coreJS names a JS module, not JVM. JVM modules: coreJVM.") &&
        native == Left("coreNative names a Native module, not JS. JS modules: coreJS."),
      s"$jvm\n$js\n$native"
    )

  "with a platform, a name without a suffix is the base name of that platform's module" in:
    val coreJs213 = module("coreJS2_13", Platform.Js)
    val coreJsTest = module("coreJS-test", Platform.Js, target = Present("coreJS/Test"))
    val kyoCoreJsIt = module("kyo-coreJS-it", Platform.Js, target = Present("kyo-coreJS/IntegrationTest"))
    val modules = Chunk(core, coreJs, coreJs213, coreJsTest, kyoCoreJsIt)
    val results = Chunk(
      Compile.named(modules, "core", Present(Platform.Js)) -> coreJs,
      Compile.named(Chunk(coreJvm, coreJs), "core", Present(Platform.Jvm)) -> coreJvm,
      Compile.named(modules, "core2_13", Present(Platform.Js)) -> coreJs213,
      Compile.named(modules, "core-test", Present(Platform.Js)) -> coreJsTest,
      Compile.named(modules, "kyo-core-it", Present(Platform.Js)) -> kyoCoreJsIt
    )
    assert(results.forall((result, expected) => result == Right(Chunk(expected))), results.toString)

  "with a platform, no match or several is an error listing that platform's modules" in:
    val otherBuild =
      Module(BuildTargetId("file:/other/#coreJS/Compile"), "coreJS", Platform.Js, "3.9.0", isSbtBuild = false)
    val unknown = Compile.named(Chunk(core, coreJs), "app", Present(Platform.Js))
    val suffixed = Compile.named(Chunk(core), "coreJS", Present(Platform.Js))
    val several = Compile.named(Chunk(core, coreJs, otherBuild), "core", Present(Platform.Js))
    assert(
      unknown == Left("No JS modules for app. JS modules: coreJS.") &&
        suffixed == Left("No JS modules for coreJS. JS modules: none.") &&
        several == Left("Several JS modules for core. JS modules: coreJS, coreJS."),
      s"$unknown\n$suffixed\n$several"
    )

  "without a platform, every module but the sbt build" in:
    val result = Compile.ofPlatform(Chunk(core, coreJs, build), platform = Absent)
    assert(result == Right(Chunk(core, coreJs)), result.toString)

  "a platform keeps its modules" in:
    val result = Compile.ofPlatform(Chunk(core, coreJs, build), Present(Platform.Js))
    assert(result == Right(Chunk(coreJs)), result.toString)

  "a platform without modules is an error" in:
    val result = Compile.ofPlatform(Chunk(core, build), Present(Platform.Native))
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
