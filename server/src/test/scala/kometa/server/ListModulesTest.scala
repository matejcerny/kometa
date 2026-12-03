package kometa.server

import kometa.bsp.BuildTargetId
import kometa.bsp.Module
import kometa.bsp.Platform
import kyo.*
import kyo.McpHandler.ToolOutcome
import kyo.test.*

class ListModulesTest extends Test[Any]:
  private def module(name: String, platform: Platform, isSbtBuild: Boolean = false): Module =
    Module(
      BuildTargetId(s"file:/work/#$name/Compile"),
      name,
      platform,
      scalaVersion = "3.9.0",
      isSbtBuild,
      isTest = false
    )

  "each module is a line with its name and platform, sorted by name" in:
    val modules =
      Chunk(module("coreNative", Platform.Native), module("core", Platform.Jvm), module("coreJS", Platform.Js))
    val outcome = ListModules.reply(modules)
    assert(!outcome.isError && text(outcome) == "core  JVM\ncoreJS  JS\ncoreNative  Native", text(outcome))

  "the sbt build module is marked" in:
    val outcome = ListModules.reply(Chunk(module("work-build", Platform.Jvm, isSbtBuild = true)))
    assert(text(outcome) == "work-build  JVM  sbt build", text(outcome))

  "no modules says so" in:
    val outcome = ListModules.reply(Chunk.empty)
    assert(!outcome.isError && text(outcome) == "No modules.", text(outcome))

  private def text(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString
end ListModulesTest
