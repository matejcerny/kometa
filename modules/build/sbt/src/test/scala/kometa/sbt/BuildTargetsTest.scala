package kometa.sbt

import kometa.domain.{ ModuleName, Platform, ScalaVersion }
import kometa.sbt.domain.{ BuildTargetId, Target, UnsupportedBuildTarget }
import kyo.*
import kyo.test.*

class BuildTargetsTest extends Test[Any]:
  private val core = BuildTargetId("file:/work/#core/Compile")

  "modules decode platform, Scala version and the sbt build module" in:
    val targets =
      """{"targets":[
        |  {"id":{"uri":"file:/work/#core/Compile"},"displayName":"core","baseDirectory":"file:/work/core/",
        |   "tags":["library"],"languageIds":["scala"],"dependencies":[],
        |   "capabilities":{"canCompile":true,"canTest":false,"canRun":false,"canDebug":false},
        |   "dataKind":"scala",
        |   "data":{"scalaOrganization":"org.scala-lang","scalaVersion":"3.9.0","scalaBinaryVersion":"3","platform":1,
        |           "jars":[],"jvmBuildTarget":{"javaHome":"file:/jdk/","javaVersion":"21"}}},
        |  {"id":{"uri":"file:/work/#coreJS/Compile"},"displayName":"coreJS","tags":[],"languageIds":["scala"],
        |   "dependencies":[],"capabilities":{},"dataKind":"scala",
        |   "data":{"scalaOrganization":"org.scala-lang","scalaVersion":"3.9.0","scalaBinaryVersion":"3","platform":2,
        |           "jars":[]}},
        |  {"id":{"uri":"file:/work/project/#work-build"},"displayName":"work-build","tags":[],"languageIds":["scala"],
        |   "dependencies":[],"capabilities":{},"dataKind":"sbt",
        |   "data":{"sbtVersion":"2.1.0","autoImports":[],"children":[],
        |           "scalaBuildTarget":{"scalaOrganization":"org.scala-lang","scalaVersion":"3.7.4",
        |                               "scalaBinaryVersion":"3","platform":1,"jars":[]}}}
        |]}""".stripMargin
    modules(targets).map: result =>
      val expected = Chunk(
        Target(core, ModuleName("core"), Platform.Jvm, ScalaVersion("3.9.0"), isSbtBuild = false, isTest = false),
        Target(
          BuildTargetId("file:/work/#coreJS/Compile"),
          ModuleName("coreJS"),
          Platform.Js,
          ScalaVersion("3.9.0"),
          isSbtBuild = false,
          isTest = false
        ),
        Target(
          BuildTargetId("file:/work/project/#work-build"),
          ModuleName("work-build"),
          Platform.Jvm,
          ScalaVersion("3.7.4"),
          isSbtBuild = true,
          isTest = false
        )
      )
      assert(result == Result.succeed(expected), result.toString)

  "a module sbt tags test is a test module" in:
    def target(config: String, tags: String): String =
      s"""{"id":{"uri":"file:/work/#core/$config"},"tags":$tags,"languageIds":["scala"],"dependencies":[],
         |  "capabilities":{},"dataKind":"scala","data":{"scalaVersion":"3.9.0","platform":1}}""".stripMargin
    val targets =
      Chunk(target("Test", """["test"]"""), target("Compile", """["library"]"""), target("IntegrationTest", "[]"))
        .mkString("""{"targets":[""", ",", "]}")
    modules(targets).map: result =>
      assert(result.map(_.map(_.isTest)) == Result.succeed(Chunk(true, false, false)), result.toString)

  "a module without displayName is named by its URI" in:
    modulesOf("scala", """{"scalaVersion":"3.9.0","platform":1}""").map: result =>
      assert(result.map(_.map(_.name)) == Result.succeed(Chunk(core.uri)), result.toString)

  "a build target without Scala data is rejected" in:
    val targets =
      """{"targets":[{"id":{"uri":"file:/work/#core/Compile"},"tags":[],"languageIds":["java"],
        |  "dependencies":[],"capabilities":{}}]}""".stripMargin
    modules(targets).map(result => assert(result.failure.map(_.id) == Present(core), result.toString))

  "platform 3 is Native; an unknown platform is rejected" in:
    for
      native <- modulesOf("scala", """{"scalaVersion":"3.9.0","platform":3}""")
      unknown <- modulesOf("scala", """{"scalaVersion":"3.9.0","platform":7}""")
    yield
      assert(native.map(_.map(_.platform)) == Result.succeed(Chunk(Platform.Native)), native.toString)
      assert(unknown.failure.exists(_.reason.contains("unknown platform")), unknown.toString)

  "sbt's platform 1 becomes JS or Native when the project id ends in JS or Native, then a Scala version" in:
    def target(id: String): String =
      s"""{"id":{"uri":"file:/work/#$id"},"tags":[],"languageIds":["scala"],"dependencies":[],
         |  "capabilities":{},"dataKind":"scala","data":{"scalaVersion":"3.9.0","platform":1}}""".stripMargin
    val ids =
      Chunk("coreNative/Compile", "kyo-coreJS/Test", "coreJS2_13/Compile", "coreJVM/Compile", "jsonJSONs/Compile")
    val targets = ids.map(target).mkString("""{"targets":[""", ",", "]}")
    modules(targets).map: result =>
      val expected = Chunk(Platform.Native, Platform.Js, Platform.Js, Platform.Jvm, Platform.Jvm)
      assert(result.map(_.map(_.platform)) == Result.succeed(expected), result.toString)

  "scala data without scalaVersion is rejected" in:
    modulesOf("scala", """{"platform":1}""").map: result =>
      assert(result.failure.map(_.id) == Present(core), result.toString)

  "sbt data without a Scala build target is rejected" in:
    modulesOf("sbt", """{"sbtVersion":"1.10.0"}""").map: result =>
      assert(result.failure.map(_.id) == Present(core), result.toString)

  "an unknown dataKind with data is rejected" in:
    modulesOf("jvm", """{"javaHome":"file:/jdk/"}""").map: result =>
      assert(result.failure.exists(_.reason.contains("no Scala data")), result.toString)

  private def modules(targets: String)(using Frame): Result[UnsupportedBuildTarget, Chunk[Target]] < Any =
    Abort.run[UnsupportedBuildTarget](Json.decode[BuildTargets](targets).getOrThrow.modules)

  /** The modules of one `core` target with this `dataKind` and `data`, and no display name. */
  private def modulesOf(dataKind: String, data: String)(using
      Frame
  ): Result[UnsupportedBuildTarget, Chunk[Target]] < Any =
    modules(
      s"""{"targets":[{"id":{"uri":"file:/work/#core/Compile"},"tags":[],"languageIds":["scala"],
         |  "dependencies":[],"capabilities":{},"dataKind":"$dataKind","data":$data}]}""".stripMargin
    )
end BuildTargetsTest
