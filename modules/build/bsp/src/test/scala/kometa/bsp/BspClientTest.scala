package kometa.bsp

import kometa.CompileStatus
import kometa.Compiled
import kometa.LogLevel
import kometa.LogLine
import kometa.Platform
import kometa.SourceEntry
import kometa.TestStatus
import kometa.Tested
import kometa.bsp.Protocol.{CompileParams, InitializeBuildParams, ScalaTestParams, SourcesParams, TestParams}
import kyo.*
import kyo.test.*
import scala.Console.RED
import scala.Console.RESET

class BspClientTest extends Test[Any]:
  private val core = Chunk(BuildTargetId("file:/work/#core/Compile"))
  private val internalErrorPrefix = "Internal error during internal operation: "

  "handshake sends initialize with the workspace URI, then initialized" in:
    for
      (clientSide, serverSide) <- WirePair.init
      server <- FakeBspServer.init(serverSide)
      _ <- BspClient.init(clientSide, workspace = Path("/work/my space"))
      _ <- server.awaitReceived("build/initialized")
      received <- server.received
    yield
      assert(received.map(_.method) == Chunk("build/initialize", "build/initialized"))
      assert(field(received.head.params, "rootUri") == Present(Structure.Value.Str("file:///work/my%20space")))

  "handshake sends the client's name and version, BSP 2.1.0, and the scala and java languages" in:
    for
      (_, server) <- FakeBspServer.connect()
      received <- server.received
    yield Structure.decode[InitializeBuildParams](received.head.params) match
      case Result.Success(params) =>
        assert(params.displayName == "kometa")
        assert(params.version.nonEmpty)
        assert(params.bspVersion == "2.1.0")
        assert(params.capabilities.languageIds == List("scala", "java"))
      case other => fail(other.toString)

  "init aborts when initialize answers with an error" in:
    for
      (clientSide, serverSide) <- WirePair.init
      _ <- FakeBspServer.init(serverSide, errors = Map("build/initialize" -> FakeBspServer.sbtError("boom")))
      result <- Abort.run[JsonRpcError | Closed](BspClient.init(clientSide, workspace = Path("/work")))
    yield assert(
      result.failure.exists(error =>
        error match
          case error: JsonRpcError => error.message.endsWith("boom")
          case _: Closed           => false
      ),
      result.toString
    )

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
    for
      (client, _) <- FakeBspServer.connect(replies = Map("workspace/buildTargets" -> targets))
      modules <- client.modules
    yield assert(
      modules == Chunk(
        Module(
          BuildTargetId("file:/work/#core/Compile"),
          "core",
          Platform.Jvm,
          "3.9.0",
          isSbtBuild = false,
          isTest = false
        ),
        Module(
          BuildTargetId("file:/work/#coreJS/Compile"),
          "coreJS",
          Platform.Js,
          "3.9.0",
          isSbtBuild = false,
          isTest = false
        ),
        Module(
          BuildTargetId("file:/work/project/#work-build"),
          "work-build",
          Platform.Jvm,
          "3.7.4",
          isSbtBuild = true,
          isTest = false
        )
      )
    )
    end for

  "a module sbt tags test is a test module" in:
    def target(config: String, tags: String): String =
      s"""{"id":{"uri":"file:/work/#core/$config"},"tags":$tags,"languageIds":["scala"],"dependencies":[],
         |  "capabilities":{},"dataKind":"scala","data":{"scalaVersion":"3.9.0","platform":1}}""".stripMargin
    val targets =
      Chunk(target("Test", """["test"]"""), target("Compile", """["library"]"""), target("IntegrationTest", "[]"))
        .mkString("""{"targets":[""", ",", "]}")
    for
      (client, _) <- FakeBspServer.connect(replies = Map("workspace/buildTargets" -> targets))
      modules <- client.modules
    yield assert(modules.map(_.isTest) == Chunk(true, false, false), modules.toString)

  "a module without displayName is named by its URI" in:
    val targets =
      """{"targets":[{"id":{"uri":"file:/work/#core/Compile"},"tags":[],"languageIds":["scala"],
        |  "dependencies":[],"capabilities":{},"dataKind":"scala","data":{"scalaVersion":"3.9.0","platform":1}}]}""".stripMargin
    for
      (client, _) <- FakeBspServer.connect(replies = Map("workspace/buildTargets" -> targets))
      modules <- client.modules
    yield assert(modules.map(_.name) == Chunk("file:/work/#core/Compile"))

  "a build target without Scala data is rejected" in:
    val targets =
      """{"targets":[{"id":{"uri":"file:/work/#core/Compile"},"tags":[],"languageIds":["java"],
        |  "dependencies":[],"capabilities":{}}]}""".stripMargin
    for
      (client, _) <- FakeBspServer.connect(replies = Map("workspace/buildTargets" -> targets))
      result <- Abort.run[UnsupportedBuildTarget](client.modules)
    yield assert(result.failure.map(_.id) == Present(BuildTargetId("file:/work/#core/Compile")))

  "platform 3 is Native; an unknown platform is rejected" in:
    for
      native <- modulesOf("scala", """{"scalaVersion":"3.9.0","platform":3}""")
      unknown <- modulesOf("scala", """{"scalaVersion":"3.9.0","platform":7}""")
    yield
      assert(native.toMaybe.map(_.map(_.platform)) == Present(Chunk(Platform.Native)), native.toString)
      assert(unknown.failure.exists(_.reason.contains("unknown platform")), unknown.toString)

  "sbt's platform 1 becomes JS or Native when the project id ends in JS or Native, then a Scala version" in:
    def target(id: String): String =
      s"""{"id":{"uri":"file:/work/#$id"},"tags":[],"languageIds":["scala"],"dependencies":[],
         |  "capabilities":{},"dataKind":"scala","data":{"scalaVersion":"3.9.0","platform":1}}""".stripMargin
    val ids =
      Chunk("coreNative/Compile", "kyo-coreJS/Test", "coreJS2_13/Compile", "coreJVM/Compile", "jsonJSONs/Compile")
    val targets = ids.map(target).mkString("""{"targets":[""", ",", "]}")
    for
      (client, _) <- FakeBspServer.connect(replies = Map("workspace/buildTargets" -> targets))
      modules <- client.modules
    yield assert(
      modules.map(_.platform) == Chunk(Platform.Native, Platform.Js, Platform.Js, Platform.Jvm, Platform.Jvm),
      modules.toString
    )

  "scala data without scalaVersion is rejected" in:
    for result <- modulesOf("scala", """{"platform":1}""")
    yield assert(result.failure.map(_.id) == Present(core.head), result.toString)

  "sbt data without a Scala build target is rejected" in:
    for result <- modulesOf("sbt", """{"sbtVersion":"1.10.0"}""")
    yield assert(result.failure.map(_.id) == Present(core.head), result.toString)

  "an unknown dataKind with data is rejected" in:
    for result <- modulesOf("jvm", """{"javaHome":"file:/jdk/"}""")
    yield assert(result.failure.exists(_.reason.contains("no Scala data")), result.toString)

  "sources drop non-file URIs and send the requested targets" in:
    val targets = core.append(BuildTargetId("file:/work/#other/Compile"))
    val sources =
      """{"items":[{"target":{"uri":"file:/work/#core/Compile"},"sources":[
        |  {"uri":"jar:file:///work/lib.jar!/","kind":2,"generated":false},
        |  {"uri":"http://example.com/A.scala","kind":1,"generated":false},
        |  {"uri":"file:/work/A.scala","kind":1,"generated":false}]}]}""".stripMargin
    for
      (client, server) <- FakeBspServer.connect(replies = Map("buildTarget/sources" -> sources))
      items <- client.sources(targets)
      received <- server.received
    yield
      val sent = received
        .filter(_.method == "buildTarget/sources")
        .map(entry => Structure.decode[SourcesParams](entry.params).toMaybe)
      assert(sent == Chunk(Present(SourcesParams(targets))), sent.toString)
      assert(
        items == Chunk(
          ModuleSources(core.head, Chunk(SourceEntry(Path("/work/A.scala"), isDirectory = false, generated = false)))
        ),
        items.toString
      )
    end for

  "diagnostics are empty before any compile" in:
    for
      (client, _) <- FakeBspServer.connect()
      stored <- client.diagnostics
    yield assert(stored.isEmpty, stored.toString)

  "each compile sends its targets and a fresh originId" in:
    val other = Chunk(BuildTargetId("file:/work/#other/Compile"))
    for
      (client, server) <- FakeBspServer.connect()
      _ <- client.compile(core)
      _ <- client.compile(other)
      received <- server.received
    yield
      val sent = received
        .filter(_.method == "buildTarget/compile")
        .map(entry => Structure.decode[CompileParams](entry.params).toMaybe)
      assert(
        sent == Chunk(Present(CompileParams(core, "kometa-1")), Present(CompileParams(other, "kometa-2"))),
        sent.toString
      )

  "a compile request that sbt fails reports Failed with sbt's message" in:
    val message = "(Compile / compileIncremental) Compilation failed"
    for
      (client, _) <- FakeBspServer.connect(errors = Map("buildTarget/compile" -> FakeBspServer.sbtError(message)))
      status <- client.compile(core).map(_.status)
    yield assert(status == CompileStatus.Failed(message), status.toString)

  "a compile returns the one-line errors sbt logged before its reply, without the tally or rendered diagnostics" in:
    def logged(messageType: Int, message: String): (String, String) =
      "build/logMessage" -> s"""{"type":$messageType,"message":"$message"}"""
    for
      (client, _) <- FakeBspServer.connect(
        replies = Map("buildTarget/compile" -> """{"statusCode":2}"""),
        beforeCompileReply = _ =>
          Chunk(
            logged(messageType = 3, "compiling 1 Scala source"),
            logged(messageType = 1, "-- [E006] Not Found Error: /work/A.scala:1:1\\n1 |boom\\n  |^^^^"),
            logged(messageType = 1, "No warnings can be incurred under -Werror"),
            logged(messageType = 2, "one warning found"),
            logged(messageType = 1, "one error found"),
            logged(messageType = 1, "2 errors found")
          )
      )
      compiled <- client.compile(core)
    yield
      val expected = Compiled(CompileStatus.Error, loggedErrors = Chunk("No warnings can be incurred under -Werror"))
      assert(compiled == expected, compiled.toString)
    end for

  "a test sends scala-test data with each target's classes, its originId counted with compiles'" in:
    val coreTest = BuildTargetId("file:/work/#core/Test")
    val otherTest = BuildTargetId("file:/work/#other/Test")
    val items = Chunk(TestClasses(coreTest, Chunk("kometa.ATest", "kometa.BTest")), TestClasses(otherTest, Chunk("*")))
    for
      (client, server) <- FakeBspServer.connect()
      _ <- client.compile(core)
      _ <- client.test(items)
      received <- server.received
    yield
      val sent = received
        .filter(_.method == "buildTarget/test")
        .map(entry => Structure.decode[TestParams](entry.params).toMaybe)
      val expected = TestParams(Chunk(coreTest, otherTest), "kometa-2", "scala-test", ScalaTestParams(items))
      assert(sent == Chunk(Present(expected)), sent.toString)

  "a test returns and passes on every line sbt logged before its reply, with its level and without colors" in:
    def logged(messageType: Int, message: String): (String, String) =
      "build/logMessage" -> s"""{"type":$messageType,"message":"$message"}"""
    for
      (client, _) <- FakeBspServer.connect(
        replies = Map("buildTarget/test" -> """{"statusCode":2}"""),
        beforeTestReply = Chunk(
          logged(messageType = 4, "running kometa.ATest"),
          logged(messageType = 3, "\\u001b[32m+ passes\\u001b[0m"),
          logged(messageType = 1, "==> X kometa.ATest.fails\\n  at kometa.ATest.scala:7"),
          logged(messageType = 2, "slow")
        )
      )
      passed <- AtomicRef.init(Chunk.empty[LogLine])
      tested <- client.test(
        Chunk(TestClasses(BuildTargetId("file:/work/#core/Test"), Chunk("*"))),
        onLog = line => passed.updateAndGet(_.append(line)).unit
      )
      passedOn <- passed.get
    yield
      val lines = Chunk(
        LogLine(LogLevel.Log, "running kometa.ATest"),
        LogLine(LogLevel.Info, "+ passes"),
        LogLine(LogLevel.Error, "==> X kometa.ATest.fails\n  at kometa.ATest.scala:7"),
        LogLine(LogLevel.Warning, "slow")
      )
      assert(tested == Tested(TestStatus.Failed, lines) && passedOn == lines, s"$tested\n$passedOn")
    end for

  "test statusCode 1 is Passed, 3 Cancelled; others are Failed" in:
    def statusOf(code: Int): TestStatus < (Async & Scope & Abort[JsonRpcError | Closed]) =
      FakeBspServer
        .connect(replies = Map("buildTarget/test" -> s"""{"statusCode":$code}"""))
        .map((client, _) => client.test(Chunk(TestClasses(core.head, Chunk("*")))).map(_.status))
    for
      passed <- statusOf(1)
      cancelled <- statusOf(3)
      error <- statusOf(2)
      unknown <- statusOf(99)
    yield assert(
      passed == TestStatus.Passed && cancelled == TestStatus.Cancelled && error == TestStatus.Failed &&
        unknown == TestStatus.Failed,
      s"$passed $cancelled $error $unknown"
    )

  "internalErrorMessage strips the prefix however often it repeats, only at the start" in:
    def stripped(operation: JsonRpcInternalError.Operation, message: String): String =
      BspClient.internalErrorMessage(JsonRpcInternalError(operation, RuntimeException(message)))
    val other = JsonRpcInternalError.Operation.Other
    val decodeResult = JsonRpcInternalError.Operation.DecodeResult
    assert(stripped(decodeResult, "boom") == "Internal error during result decode: boom")
    assert(stripped(other, "boom") == "boom")
    assert(stripped(other, internalErrorPrefix + "boom") == "boom")
    assert(stripped(other, s"boom: ${internalErrorPrefix}bang") == s"boom: ${internalErrorPrefix}bang")

  "a compile failure from a color terminal reports Failed without the color codes" in:
    val colored = s"(Compile / ${RED}compileIncremental$RESET) Compilation failed"
    for
      (client, _) <- FakeBspServer.connect(errors = Map("buildTarget/compile" -> FakeBspServer.sbtError(colored)))
      status <- client.compile(core).map(_.status)
    yield
      val expected = CompileStatus.Failed("(Compile / compileIncremental) Compilation failed")
      assert(status == expected, status.toString)

  "a compile failed with a real internal error reports Failed without the prefix" in:
    val message = "(Compile / compileIncremental) Compilation failed"
    val error = JsonRpcInternalError(JsonRpcInternalError.Operation.Other, RuntimeException(message))
    for
      (client, _) <- FakeBspServer.connect(errors = Map("buildTarget/compile" -> error))
      status <- client.compile(core).map(_.status)
    yield assert(status == CompileStatus.Failed(message), status.toString)

  "compile statusCode 3 is Cancelled; 0 and unknown codes are Error" in:
    def statusOf(code: Int): CompileStatus < (Async & Scope & Abort[JsonRpcError | Closed]) =
      FakeBspServer
        .connect(replies = Map("buildTarget/compile" -> s"""{"statusCode":$code}"""))
        .map((client, _) => client.compile(core).map(_.status))
    for
      cancelled <- statusOf(3)
      zero <- statusOf(0)
      unknown <- statusOf(99)
    yield
      assert(cancelled == CompileStatus.Cancelled, cancelled.toString)
      assert(zero == CompileStatus.Error, zero.toString)
      assert(unknown == CompileStatus.Error, unknown.toString)

  "a compile failed with a non-internal error aborts" in:
    val error = JsonRpcMethodNotFoundError("buildTarget/compile", available = Chunk.empty)
    for
      (client, _) <- FakeBspServer.connect(errors = Map("buildTarget/compile" -> error))
      result <- Abort.run[JsonRpcError | Closed](client.compile(core))
    yield assert(
      result.failure.exists(error =>
        error match
          case error: JsonRpcError => error.code == -32601
          case _: Closed           => false
      ),
      result.toString
    )

  "reload asks sbt to reload the build" in:
    for
      (client, server) <- FakeBspServer.connect()
      _ <- client.reload
      received <- server.received
    yield assert(received.map(_.method).contains("workspace/reload"))

  "shutdown sends exit after sbt confirms shutdown" in:
    for
      (client, server) <- FakeBspServer.connect()
      _ <- client.shutdown
      _ <- server.awaitReceived("build/exit")
      received <- server.received
    yield assert(received.map(_.method).takeRight(2) == Chunk("build/shutdown", "build/exit"))

  "calls fail with Closed after the server side closes the transport" in:
    for
      (clientSide, serverSide) <- WirePair.init
      _ <- FakeBspServer.init(serverSide)
      client <- BspClient.init(clientSide, workspace = Path("/work"))
      _ <- serverSide.close
      result <- Abort.run[JsonRpcError | Closed](client.reload)
    yield assert(
      result.failure.exists(error =>
        error match
          case _: Closed       => true
          case _: JsonRpcError => false
      ),
      result.toString
    )

  private def modulesOf(dataKind: String, data: String)(using
      Frame
  ): Result[UnsupportedBuildTarget, Chunk[Module]] < (Async & Scope & Abort[JsonRpcError | Closed]) =
    val targets =
      s"""{"targets":[{"id":{"uri":"file:/work/#core/Compile"},"tags":[],"languageIds":["scala"],
         |  "dependencies":[],"capabilities":{},"dataKind":"$dataKind","data":$data}]}""".stripMargin
    FakeBspServer
      .connect(replies = Map("workspace/buildTargets" -> targets))
      .map((client, _) => Abort.run[UnsupportedBuildTarget](client.modules))

  private def field(value: Structure.Value, name: String): Maybe[Structure.Value] =
    value match
      case Structure.Value.Record(fields) => Maybe.fromOption(fields.find(_._1 == name).map(_._2))
      case _                              => Absent
end BspClientTest
