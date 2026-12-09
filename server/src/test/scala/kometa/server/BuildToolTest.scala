package kometa.server

import kometa.domain.{ Module as Listed, ModuleId, ModuleName, Platform, ScalaVersion }
import kometa.sbt.domain.{ BuildTargetId, Target }
import kometa.server.domain.{ BuildToolInput, Request, Target as ToolTarget, WorkspaceName }
import kyo.*
import kyo.test.*

class BuildToolTest extends Test[Any]:
  private def module(
      name: String,
      platform: Platform = Platform.Jvm,
      isSbtBuild: Boolean = false,
      target: Maybe[String] = Absent
  ): Target =
    val id = BuildTargetId(s"file:/work/#${target.getOrElse(s"$name/Compile")}")
    Target(id, ModuleName(name), platform, scalaVersion = ScalaVersion("3.9.0"), isSbtBuild, isTest = false)

  private val core = module("core")
  private val coreJs = module("coreJS", Platform.Js)
  private val coreJvm = module("coreJVM")
  private val coreNative = module("coreNative", Platform.Native)
  private def listed(name: String, platform: Platform = Platform.Jvm, isSbtBuild: Boolean = false): Listed =
    Listed(ModuleId(name), ModuleName(name), baseName = name, platform, isSbtBuild, isTest = false)

  private val listedCore = listed("core")
  private val listedCoreJs = listed("coreJS", Platform.Js)
  private val listedBuild = listed("work-build", isSbtBuild = true)

  "a request takes each scope's fields and the platform, in any case" in:
    val file = BuildTool.request(BuildToolInput(scope = "file", path = Present("A.scala")))
    val named = BuildTool.request(
      BuildToolInput(scope = "module", workspace = Present("work"), module = Present("core"), platform = Present("js"))
    )
    val all =
      BuildTool.request(BuildToolInput(scope = "all", workspace = Present("work"), platform = Present("NATIVE")))
    assert(
      file == Right(Request(ToolTarget.File("A.scala"), platform = Absent)) &&
        named == Right(Request(ToolTarget.Named(WorkspaceName("work"), ModuleName("core")), Present(Platform.Js))) &&
        all == Right(Request(ToolTarget.All(WorkspaceName("work")), Present(Platform.Native))),
      s"$file\n$named\n$all"
    )

  "a field the scope needs but is missing is an error naming it" in:
    val file = BuildTool.request(BuildToolInput(scope = "file"))
    val named = BuildTool.request(BuildToolInput(scope = "module", workspace = Present("work")))
    val all = BuildTool.request(BuildToolInput(scope = "all"))
    assert(
      file == Left("Scope file needs path.") && named == Left("Scope module needs module.") &&
        all == Left("Scope all needs workspace."),
      s"$file\n$named\n$all"
    )

  "a field the scope doesn't take is an error naming it" in:
    val file = BuildTool.request(BuildToolInput(scope = "file", path = Present("A.scala"), module = Present("core")))
    val named = BuildTool.request(
      BuildToolInput(
        scope = "module",
        path = Present("A.scala"),
        workspace = Present("work"),
        module = Present("core")
      )
    )
    val all = BuildTool.request(
      BuildToolInput(scope = "all", path = Present("A.scala"), workspace = Present("work"), module = Present("core"))
    )
    assert(
      file == Left("Scope file takes no module.") && named == Left("Scope module takes no path.") &&
        all == Left("Scope all takes no path or module."),
      s"$file\n$named\n$all"
    )

  "an unknown scope is an error listing the known ones" in:
    val result = BuildTool.request(BuildToolInput(scope = "everything"))
    assert(result == Left("Unknown scope: everything. Known: file, module, all."), result.toString)

  "an unknown platform is an error listing the known ones" in:
    val result =
      BuildTool.request(BuildToolInput(scope = "all", workspace = Present("work"), platform = Present("wasm")))
    assert(result == Left("Unknown platform: wasm. Known: JVM, JS, Native."), result.toString)

  "named finds the module by name" in:
    assert(BuildTool.named(Chunk(core, coreJs), ModuleName("coreJS"), platform = Absent) == Right(Chunk(coreJs)))

  "an unknown module name is an error listing the known names, sorted" in:
    val result = BuildTool.named(Chunk(coreJs, core), ModuleName("app"), platform = Absent)
    assert(result == Left("Unknown module: app. Known: core, coreJS."), result.toString)

  "with a platform, a module of that platform is found by its name" in:
    val js = BuildTool.named(Chunk(core, coreJs), ModuleName("coreJS"), Present(Platform.Js))
    val suffixedJvm = BuildTool.named(Chunk(coreJvm, coreJs), ModuleName("coreJVM"), Present(Platform.Jvm))
    val unsuffixedJvm = BuildTool.named(Chunk(core, coreJs), ModuleName("core"), Present(Platform.Jvm))
    assert(
      js == Right(Chunk(coreJs)) && suffixedJvm == Right(Chunk(coreJvm)) && unsuffixedJvm == Right(Chunk(core)),
      s"$js\n$suffixedJvm\n$unsuffixedJvm"
    )

  "with a platform, a name with another platform's suffix is rejected" in:
    val crossProject = Chunk(coreJvm, coreJs, coreNative)
    val jvm = BuildTool.named(crossProject, ModuleName("coreJVM"), Present(Platform.Js))
    val js = BuildTool.named(crossProject, ModuleName("coreJS"), Present(Platform.Jvm))
    val native = BuildTool.named(crossProject, ModuleName("coreNative"), Present(Platform.Js))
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
      BuildTool.named(modules, ModuleName("core"), Present(Platform.Js)) -> coreJs,
      BuildTool.named(Chunk(coreJvm, coreJs), ModuleName("core"), Present(Platform.Jvm)) -> coreJvm,
      BuildTool.named(modules, ModuleName("core2_13"), Present(Platform.Js)) -> coreJs213,
      BuildTool.named(modules, ModuleName("core-test"), Present(Platform.Js)) -> coreJsTest,
      BuildTool.named(modules, ModuleName("kyo-core-it"), Present(Platform.Js)) -> kyoCoreJsIt
    )
    assert(results.forall((result, expected) => result == Right(Chunk(expected))), results.toString)

  "with a platform, no match or several is an error listing that platform's modules" in:
    val otherBuild =
      Target(
        BuildTargetId("file:/other/#coreJS/Compile"),
        ModuleName("coreJS"),
        Platform.Js,
        ScalaVersion("3.9.0"),
        isSbtBuild = false,
        isTest = false
      )
    val unknown = BuildTool.named(Chunk(core, coreJs), ModuleName("app"), Present(Platform.Js))
    val suffixed = BuildTool.named(Chunk(core), ModuleName("coreJS"), Present(Platform.Js))
    val several = BuildTool.named(Chunk(core, coreJs, otherBuild), ModuleName("core"), Present(Platform.Js))
    assert(
      unknown == Left("No JS modules for app. JS modules: coreJS.") &&
        suffixed == Left("No JS modules for coreJS. JS modules: none.") &&
        several == Left("Several JS modules for core. JS modules: coreJS, coreJS."),
      s"$unknown\n$suffixed\n$several"
    )

  "without a platform, every module but the sbt build" in:
    val result = BuildTool.ofPlatform(Chunk(listedCore, listedCoreJs, listedBuild), platform = Absent)
    assert(result == Right(Chunk(listedCore, listedCoreJs)), result.toString)

  "a platform keeps its modules" in:
    val result = BuildTool.ofPlatform(Chunk(listedCore, listedCoreJs, listedBuild), Present(Platform.Js))
    assert(result == Right(Chunk(listedCoreJs)), result.toString)

  "a platform without modules is an error" in:
    val result = BuildTool.ofPlatform(Chunk(listedCore, listedBuild), Present(Platform.Native))
    assert(result == Left("No Native modules."), result.toString)
end BuildToolTest
