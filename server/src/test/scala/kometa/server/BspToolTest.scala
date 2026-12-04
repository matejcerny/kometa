package kometa.server

import kometa.Module as Listed
import kometa.ModuleId
import kometa.Platform
import kometa.bsp.BuildTargetId
import kometa.bsp.Module
import kyo.*
import kyo.test.*

class BspToolTest extends Test[Any]:
  private def module(
      name: String,
      platform: Platform = Platform.Jvm,
      isSbtBuild: Boolean = false,
      target: Maybe[String] = Absent
  ): Module =
    val id = BuildTargetId(s"file:/work/#${target.getOrElse(s"$name/Compile")}")
    Module(id, name, platform, scalaVersion = "3.9.0", isSbtBuild, isTest = false)

  private val core = module("core")
  private val coreJs = module("coreJS", Platform.Js)
  private val coreJvm = module("coreJVM")
  private val coreNative = module("coreNative", Platform.Native)
  private def listed(name: String, platform: Platform = Platform.Jvm, isSbtBuild: Boolean = false): Listed =
    Listed(ModuleId(name), name, baseName = name, platform, isSbtBuild, isTest = false)

  private val listedCore = listed("core")
  private val listedCoreJs = listed("coreJS", Platform.Js)
  private val listedBuild = listed("work-build", isSbtBuild = true)

  "a request takes each scope's fields and the platform, in any case" in:
    val file = BspTool.request(BspTool.Input(scope = "file", path = Present("A.scala")))
    val named = BspTool.request(
      BspTool.Input(scope = "module", workspace = Present("work"), module = Present("core"), platform = Present("js"))
    )
    val all = BspTool.request(BspTool.Input(scope = "all", workspace = Present("work"), platform = Present("NATIVE")))
    assert(
      file == Right(BspTool.Request(BspTool.Target.File("A.scala"), platform = Absent)) &&
        named == Right(BspTool.Request(BspTool.Target.Named("work", "core"), Present(Platform.Js))) &&
        all == Right(BspTool.Request(BspTool.Target.All("work"), Present(Platform.Native))),
      s"$file\n$named\n$all"
    )

  "a field the scope needs but is missing is an error naming it" in:
    val file = BspTool.request(BspTool.Input(scope = "file"))
    val named = BspTool.request(BspTool.Input(scope = "module", workspace = Present("work")))
    val all = BspTool.request(BspTool.Input(scope = "all"))
    assert(
      file == Left("Scope file needs path.") && named == Left("Scope module needs module.") &&
        all == Left("Scope all needs workspace."),
      s"$file\n$named\n$all"
    )

  "a field the scope doesn't take is an error naming it" in:
    val file = BspTool.request(BspTool.Input(scope = "file", path = Present("A.scala"), module = Present("core")))
    val named = BspTool.request(
      BspTool.Input(scope = "module", path = Present("A.scala"), workspace = Present("work"), module = Present("core"))
    )
    val all = BspTool.request(
      BspTool.Input(scope = "all", path = Present("A.scala"), workspace = Present("work"), module = Present("core"))
    )
    assert(
      file == Left("Scope file takes no module.") && named == Left("Scope module takes no path.") &&
        all == Left("Scope all takes no path or module."),
      s"$file\n$named\n$all"
    )

  "an unknown scope is an error listing the known ones" in:
    val result = BspTool.request(BspTool.Input(scope = "everything"))
    assert(result == Left("Unknown scope: everything. Known: file, module, all."), result.toString)

  "an unknown platform is an error listing the known ones" in:
    val result = BspTool.request(BspTool.Input(scope = "all", workspace = Present("work"), platform = Present("wasm")))
    assert(result == Left("Unknown platform: wasm. Known: JVM, JS, Native."), result.toString)

  "named finds the module by name" in:
    assert(BspTool.named(Chunk(core, coreJs), "coreJS", platform = Absent) == Right(Chunk(coreJs)))

  "an unknown module name is an error listing the known names, sorted" in:
    val result = BspTool.named(Chunk(coreJs, core), "app", platform = Absent)
    assert(result == Left("Unknown module: app. Known: core, coreJS."), result.toString)

  "with a platform, a module of that platform is found by its name" in:
    val js = BspTool.named(Chunk(core, coreJs), "coreJS", Present(Platform.Js))
    val suffixedJvm = BspTool.named(Chunk(coreJvm, coreJs), "coreJVM", Present(Platform.Jvm))
    val unsuffixedJvm = BspTool.named(Chunk(core, coreJs), "core", Present(Platform.Jvm))
    assert(
      js == Right(Chunk(coreJs)) && suffixedJvm == Right(Chunk(coreJvm)) && unsuffixedJvm == Right(Chunk(core)),
      s"$js\n$suffixedJvm\n$unsuffixedJvm"
    )

  "with a platform, a name with another platform's suffix is rejected" in:
    val crossProject = Chunk(coreJvm, coreJs, coreNative)
    val jvm = BspTool.named(crossProject, "coreJVM", Present(Platform.Js))
    val js = BspTool.named(crossProject, "coreJS", Present(Platform.Jvm))
    val native = BspTool.named(crossProject, "coreNative", Present(Platform.Js))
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
      BspTool.named(modules, "core", Present(Platform.Js)) -> coreJs,
      BspTool.named(Chunk(coreJvm, coreJs), "core", Present(Platform.Jvm)) -> coreJvm,
      BspTool.named(modules, "core2_13", Present(Platform.Js)) -> coreJs213,
      BspTool.named(modules, "core-test", Present(Platform.Js)) -> coreJsTest,
      BspTool.named(modules, "kyo-core-it", Present(Platform.Js)) -> kyoCoreJsIt
    )
    assert(results.forall((result, expected) => result == Right(Chunk(expected))), results.toString)

  "with a platform, no match or several is an error listing that platform's modules" in:
    val otherBuild =
      Module(
        BuildTargetId("file:/other/#coreJS/Compile"),
        "coreJS",
        Platform.Js,
        "3.9.0",
        isSbtBuild = false,
        isTest = false
      )
    val unknown = BspTool.named(Chunk(core, coreJs), "app", Present(Platform.Js))
    val suffixed = BspTool.named(Chunk(core), "coreJS", Present(Platform.Js))
    val several = BspTool.named(Chunk(core, coreJs, otherBuild), "core", Present(Platform.Js))
    assert(
      unknown == Left("No JS modules for app. JS modules: coreJS.") &&
        suffixed == Left("No JS modules for coreJS. JS modules: none.") &&
        several == Left("Several JS modules for core. JS modules: coreJS, coreJS."),
      s"$unknown\n$suffixed\n$several"
    )

  "without a platform, every module but the sbt build" in:
    val result = BspTool.ofPlatform(Chunk(listedCore, listedCoreJs, listedBuild), platform = Absent)
    assert(result == Right(Chunk(listedCore, listedCoreJs)), result.toString)

  "a platform keeps its modules" in:
    val result = BspTool.ofPlatform(Chunk(listedCore, listedCoreJs, listedBuild), Present(Platform.Js))
    assert(result == Right(Chunk(listedCoreJs)), result.toString)

  "a platform without modules is an error" in:
    val result = BspTool.ofPlatform(Chunk(listedCore, listedBuild), Present(Platform.Native))
    assert(result == Left("No Native modules."), result.toString)
end BspToolTest
