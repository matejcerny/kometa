package kometa.bsp

import kyo.*
import kyo.test.*

class BspClientTest extends Test[Any]:
  private val core = Chunk(BuildTargetId("file:/work/#core/Compile"))
  private val internalErrorPrefix = "Internal error during internal operation: "

  "handshake sends initialize with the workspace URI, then initialized" in {
    for
      (clientSide, serverSide) <- WirePair.init
      server <- FakeBspServer.init(serverSide)
      _ <- BspClient.init(clientSide, workspace = Path("/work/my space"))
      _ <- server.awaitReceived("build/initialized")
      received <- server.received
    yield
      assert(received.map(_.method) == Chunk("build/initialize", "build/initialized"))
      assert(field(received.head.params, "rootUri") == Present(Structure.Value.Str("file:///work/my%20space")))
  }

  "modules decode platform, Scala version and the sbt build module" in {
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
    for
      (client, _) <- FakeBspServer.connect(replies = Map("workspace/buildTargets" -> targets))
      modules <- client.modules
    yield assert(
      modules == Chunk(
        Module(BuildTargetId("file:/work/#core/Compile"), "core", Platform.Jvm, "3.9.0", isSbtBuild = false),
        Module(BuildTargetId("file:/work/#coreJS/Compile"), "coreJS", Platform.Js, "3.9.0", isSbtBuild = false),
        Module(BuildTargetId("file:/work/project/#work-build"), "work-build", Platform.Jvm, "3.7.4", isSbtBuild = true)
      )
    )
  }

  "a module without displayName is named by its URI" in {
    val targets =
      """{"targets":[{"id":{"uri":"file:/work/#core/Compile"},"tags":[],"languageIds":["scala"],
        |  "dependencies":[],"capabilities":{},"dataKind":"scala","data":{"scalaVersion":"3.9.0","platform":1}}]}""".stripMargin
    for
      (client, _) <- FakeBspServer.connect(replies = Map("workspace/buildTargets" -> targets))
      modules <- client.modules
    yield assert(modules.map(_.name) == Chunk("file:/work/#core/Compile"))
  }

  "a build target without Scala data is rejected" in {
    val targets =
      """{"targets":[{"id":{"uri":"file:/work/#core/Compile"},"tags":[],"languageIds":["java"],
        |  "dependencies":[],"capabilities":{}}]}""".stripMargin
    for
      (client, _) <- FakeBspServer.connect(replies = Map("workspace/buildTargets" -> targets))
      result <- Abort.run[UnsupportedBuildTarget](client.modules)
    yield assert(result.failure.map(_.id) == Present(BuildTargetId("file:/work/#core/Compile")))
  }

  "a compile request that sbt fails reports Failed with sbt's message" in {
    val message = "(Compile / compileIncremental) Compilation failed"
    for
      (client, _) <- FakeBspServer.connect(errors = Map("buildTarget/compile" -> FakeBspServer.sbtError(message)))
      status <- client.compile(core)
    yield assert(status == CompileStatus.Failed(message), status.toString)
  }

  "internalErrorMessage strips the prefix however often it repeats, only at the start" in {
    def stripped(operation: JsonRpcInternalError.Operation, message: String): String =
      BspClient.internalErrorMessage(JsonRpcInternalError(operation, RuntimeException(message)))
    val other = JsonRpcInternalError.Operation.Other
    val decodeResult = JsonRpcInternalError.Operation.DecodeResult
    assert(stripped(decodeResult, "boom") == "Internal error during result decode: boom")
    assert(stripped(other, "boom") == "boom")
    assert(stripped(other, internalErrorPrefix + "boom") == "boom")
    assert(stripped(other, s"boom: ${internalErrorPrefix}bang") == s"boom: ${internalErrorPrefix}bang")
  }

  "a compile failed with a real internal error reports Failed without the prefix" in {
    val message = "(Compile / compileIncremental) Compilation failed"
    val error = JsonRpcInternalError(JsonRpcInternalError.Operation.Other, RuntimeException(message))
    for
      (client, _) <- FakeBspServer.connect(errors = Map("buildTarget/compile" -> error))
      status <- client.compile(core)
    yield assert(status == CompileStatus.Failed(message), status.toString)
  }

  "compile statusCode 3 is Cancelled; 0 and unknown codes are Error" in {
    def statusOf(code: Int): CompileStatus < (Async & Scope & Abort[JsonRpcError | Closed]) =
      FakeBspServer
        .connect(replies = Map("buildTarget/compile" -> s"""{"statusCode":$code}"""))
        .map((client, _) => client.compile(core))
    for
      cancelled <- statusOf(3)
      zero <- statusOf(0)
      unknown <- statusOf(99)
    yield
      assert(cancelled == CompileStatus.Cancelled, cancelled.toString)
      assert(zero == CompileStatus.Error, zero.toString)
      assert(unknown == CompileStatus.Error, unknown.toString)
  }

  "a compile failed with a non-internal error aborts" in {
    val error = JsonRpcMethodNotFoundError("buildTarget/compile", available = Chunk.empty)
    for
      (client, _) <- FakeBspServer.connect(errors = Map("buildTarget/compile" -> error))
      result <- Abort.run[JsonRpcError | Closed](client.compile(core))
    yield assert(
      result.failure.exists {
        case error: JsonRpcError => error.code == -32601
        case _: Closed           => false
      },
      result.toString
    )
  }

  "reload asks sbt to reload the build" in {
    for
      (client, server) <- FakeBspServer.connect()
      _ <- client.reload
      received <- server.received
    yield assert(received.map(_.method).contains("workspace/reload"))
  }

  "shutdown sends exit after sbt confirms shutdown" in {
    for
      (client, server) <- FakeBspServer.connect()
      _ <- client.shutdown
      _ <- server.awaitReceived("build/exit")
      received <- server.received
    yield assert(received.map(_.method).takeRight(2) == Chunk("build/shutdown", "build/exit"))
  }

  private def field(value: Structure.Value, name: String): Maybe[Structure.Value] =
    value match
      case Structure.Value.Record(fields) => Maybe.fromOption(fields.find(_._1 == name).map(_._2))
      case _                              => Absent
end BspClientTest
