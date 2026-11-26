package kometa.server

import kometa.bsp.BuildTargetId
import kometa.bsp.CompileStatus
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

  "the reply shows errors and warnings by path, one-based, and drops hints" in:
    val file = FileDiagnostics(
      BuildTargetId("file:/work/#core/Compile"),
      "file:///work/core/A.scala",
      Chunk(
        Diagnostic(Position(1, 2), Position(1, 5), Severity.Error, "boom"),
        Diagnostic(Position(3, 0), Position(3, 1), Severity.Warning, "unused"),
        Diagnostic(Position(4, 0), Position(4, 1), Severity.Hint, "consider")
      )
    )
    val outcome = Compile.reply(CompileStatus.Error, Chunk(file))
    val expected = "Compilation failed.\n/work/core/A.scala:2:3: error: boom\n/work/core/A.scala:4:1: warning: unused"
    assert(!outcome.isError && text(outcome) == expected, text(outcome))

  private def text(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString
end CompileTest
