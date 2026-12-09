package kometa.server

import kometa.domain.{ Module, ModuleId, ModuleName, Platform }
import kyo.*
import kyo.McpHandler.ToolOutcome
import kyo.test.*

class ListModulesTest extends Test[Any]:
  private def module(name: String, platform: Platform, isSbtBuild: Boolean = false): Module =
    Module(ModuleId(name), ModuleName(name), baseName = name, platform, isSbtBuild, isTest = false)

  "each module is a line with its name and platform, sorted by name" in:
    val modules =
      Chunk(module("coreNative", Platform.Native), module("core", Platform.Jvm), module("coreJS", Platform.Js))
    val outcome = ListModules.reply(modules)
    assert(!outcome.isError && text(outcome) == "core  JVM\ncoreJS  JS\ncoreNative  Native", text(outcome))

  "the sbt build module is marked" in:
    val outcome = ListModules.reply(Chunk(module("work-build", Platform.Jvm, isSbtBuild = true)))
    assert(text(outcome) == "work-build  JVM  sbt build", text(outcome))

  "the reply shows no module IDs" in:
    val core = module("core", Platform.Jvm).copy(id = ModuleId("file:/work/#core/Compile"))
    val other = core.copy(id = ModuleId("file:/other/#core/Compile"))
    val replies = Chunk(core, other).map(module => text(ListModules.reply(Chunk(module))))
    assert(replies == Chunk("core  JVM", "core  JVM"), replies.toString)

  "no modules says so" in:
    val outcome = ListModules.reply(Chunk.empty)
    assert(!outcome.isError && text(outcome) == "No modules.", text(outcome))

  private def text(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString
end ListModulesTest
