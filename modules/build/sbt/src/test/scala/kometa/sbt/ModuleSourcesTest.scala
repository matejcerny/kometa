package kometa.sbt

import kometa.domain.{ ModuleName, Platform, ScalaVersion, SourceEntry }
import kometa.sbt.domain.{ BuildTargetId, Target }
import kyo.*
import kyo.test.*

class ModuleSourcesTest extends Test[Any]:
  private val core = BuildTargetId("file:/work/#core/Compile")
  private val coreJs = BuildTargetId("file:/work/#coreJS/Compile")
  private val coreNative = BuildTargetId("file:/work/#coreNative/Compile")

  "sources decode file URIs, directories and generated folders" in:
    val sources =
      """{"items":[{"target":{"uri":"file:/work/#core/Compile"},"roots":["file:/work/core/"],
        |  "sources":[
        |    {"uri":"file:/work/core/src/main/scala/","kind":2,"generated":false},
        |    {"uri":"file:///work/core/target/src_managed/main/","kind":2,"generated":true},
        |    {"uri":"file:/work/my%20dir/A.scala","kind":1,"generated":false}]}]}""".stripMargin
    val items = Json.decode[Sources](sources).map(_.items)
    val expected = Chunk(
      domain.ModuleSources(
        core,
        Chunk(
          SourceEntry(Path("/work/core/src/main/scala"), isDirectory = true, generated = false),
          SourceEntry(Path("/work/core/target/src_managed/main"), isDirectory = true, generated = true),
          SourceEntry(Path("/work/my dir/A.scala"), isDirectory = false, generated = false)
        )
      )
    )
    assert(items == Result.succeed(expected), items.toString)

  "sources drop non-file URIs" in:
    val sources =
      """{"items":[{"target":{"uri":"file:/work/#core/Compile"},"sources":[
        |  {"uri":"jar:file:///work/lib.jar!/","kind":2,"generated":false},
        |  {"uri":"http://example.com/A.scala","kind":1,"generated":false},
        |  {"uri":"file:/work/A.scala","kind":1,"generated":false}]}]}""".stripMargin
    val items = Json.decode[Sources](sources).map(_.items)
    val expected =
      Chunk(
        domain.ModuleSources(core, Chunk(SourceEntry(Path("/work/A.scala"), isDirectory = false, generated = false)))
      )
    assert(items == Result.succeed(expected), items.toString)

  "a file belongs to the module whose sources contain it, JVM first when shared" in:
    val modules = Chunk(
      Target(coreJs, ModuleName("coreJS"), Platform.Js, ScalaVersion("3.9.0"), isSbtBuild = false, isTest = false),
      Target(core, ModuleName("core"), Platform.Jvm, ScalaVersion("3.9.0"), isSbtBuild = false, isTest = false)
    )
    val sources = Chunk(
      domain.ModuleSources(coreJs, Chunk(directory("/work/core/shared/src"), directory("/work/core/js/src"))),
      domain.ModuleSources(core, Chunk(directory("/work/core/shared/src"), directory("/work/core/jvm/src")))
    )
    def owner(file: String): Maybe[ModuleName] = ModuleSources.moduleOf(Path(file), modules, sources).map(_.name)
    assert(owner("/work/core/shared/src/a/A.scala") == Present(ModuleName("core")))
    assert(owner("/work/core/js/src/a/A.scala") == Present(ModuleName("coreJS")))
    assert(owner("/work/core/jsx/A.scala") == Absent)

  "a directory entry doesn't contain the directory itself" in
    assert(!directory("/work/core/src").contains(Path("/work/core/src")))

  "a file entry matches only its exact path" in:
    val entry = SourceEntry(Path("/work/core/A.scala"), isDirectory = false, generated = false)
    assert(entry.contains(Path("/work/core/A.scala")))
    assert(!entry.contains(Path("/work/core/A.scala/B.scala")))
    assert(!entry.contains(Path("/work/core/A.scala.bak")))

  "a file shared only by JS and Native goes to the first in modules order" in:
    val js =
      Target(coreJs, ModuleName("coreJS"), Platform.Js, ScalaVersion("3.9.0"), isSbtBuild = false, isTest = false)
    val native =
      Target(
        coreNative,
        ModuleName("coreNative"),
        Platform.Native,
        ScalaVersion("3.9.0"),
        isSbtBuild = false,
        isTest = false
      )
    val sources = Chunk(
      domain.ModuleSources(coreJs, Chunk(directory("/work/core/shared/src"))),
      domain.ModuleSources(coreNative, Chunk(directory("/work/core/shared/src")))
    )
    def owner(modules: Chunk[Target]): Maybe[ModuleName] =
      ModuleSources.moduleOf(Path("/work/core/shared/src/A.scala"), modules, sources).map(_.name)
    assert(owner(Chunk(native, js)) == Present(ModuleName("coreNative")))
    assert(owner(Chunk(js, native)) == Present(ModuleName("coreJS")))

  "an owner missing from modules gives Absent" in:
    val modules =
      Chunk(Target(core, ModuleName("core"), Platform.Jvm, ScalaVersion("3.9.0"), isSbtBuild = false, isTest = false))
    val sources = Chunk(domain.ModuleSources(coreJs, Chunk(directory("/work/core/js/src"))))
    assert(ModuleSources.moduleOf(Path("/work/core/js/src/A.scala"), modules, sources) == Absent)

  "generated directories own their files" in:
    val modules =
      Chunk(Target(core, ModuleName("core"), Platform.Jvm, ScalaVersion("3.9.0"), isSbtBuild = false, isTest = false))
    val generated = SourceEntry(Path("/work/core/target/src_managed/main"), isDirectory = true, generated = true)
    val sources = Chunk(domain.ModuleSources(core, Chunk(generated)))
    val owner = ModuleSources.moduleOf(Path("/work/core/target/src_managed/main/A.scala"), modules, sources)
    assert(owner.map(_.name) == Present(ModuleName("core")))

  private def directory(path: String): SourceEntry = SourceEntry(Path(path), isDirectory = true, generated = false)
end ModuleSourcesTest
