package kometa.bsp

import kyo.*
import kyo.test.*

class ModuleSourcesTest extends Test[Any]:
  private val core = BuildTargetId("file:/work/#core/Compile")
  private val coreJs = BuildTargetId("file:/work/#coreJS/Compile")

  "sources decode file URIs, directories and generated folders" in {
    val sources =
      """{"items":[{"target":{"uri":"file:/work/#core/Compile"},"roots":["file:/work/core/"],
        |  "sources":[
        |    {"uri":"file:/work/core/src/main/scala/","kind":2,"generated":false},
        |    {"uri":"file:///work/core/target/src_managed/main/","kind":2,"generated":true},
        |    {"uri":"file:/work/my%20dir/A.scala","kind":1,"generated":false}]}]}""".stripMargin
    for
      (client, server) <- FakeBspServer.connect(replies = Map("buildTarget/sources" -> sources))
      items <- client.sources(Chunk(core))
      received <- server.received
    yield
      assert(received.map(_.method).contains("buildTarget/sources"))
      assert(
        items == Chunk(
          ModuleSources(
            core,
            Chunk(
              SourceEntry(Path("/work/core/src/main/scala"), isDirectory = true, generated = false),
              SourceEntry(Path("/work/core/target/src_managed/main"), isDirectory = true, generated = true),
              SourceEntry(Path("/work/my dir/A.scala"), isDirectory = false, generated = false)
            )
          )
        ),
        items.toString
      )
    end for
  }

  "a file belongs to the module whose sources contain it, JVM first when shared" in {
    val modules = Chunk(
      Module(coreJs, "coreJS", Platform.Js, "3.9.0", isSbtBuild = false),
      Module(core, "core", Platform.Jvm, "3.9.0", isSbtBuild = false)
    )
    def directory(path: String) = SourceEntry(Path(path), isDirectory = true, generated = false)
    val sources = Chunk(
      ModuleSources(coreJs, Chunk(directory("/work/core/shared/src"), directory("/work/core/js/src"))),
      ModuleSources(core, Chunk(directory("/work/core/shared/src"), directory("/work/core/jvm/src")))
    )
    def owner(file: String) = ModuleSources.moduleOf(Path(file), modules, sources).map(_.name)
    assert(owner("/work/core/shared/src/a/A.scala") == Present("core"))
    assert(owner("/work/core/js/src/a/A.scala") == Present("coreJS"))
    assert(owner("/work/core/jsx/A.scala") == Absent)
  }
end ModuleSourcesTest
