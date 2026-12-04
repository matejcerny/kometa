package kometa.bsp

import kometa.CompileStatus
import kometa.Compiled
import kometa.LogLevel
import kometa.Severity
import kometa.TestStatus
import kometa.server.FailedTest
import kometa.server.JUnitReport
import kyo.*
import kyo.test.*

class Sbt1EndToEndTest
    extends SbtEndToEndTest(
      "1.12.9",
      // sbt 1.x fails the request instead of answering `statusCode: 2`.
      failedCompile = CompileStatus.Failed("(Compile / compileIncremental) Compilation failed"),
      notFound = "not found: value notASetting",
      diagnosticsToEveryClient = true
    )

class Sbt2EndToEndTest
    extends SbtEndToEndTest(
      "2.1.0",
      failedCompile = CompileStatus.Error,
      notFound = "Not found: notASetting",
      diagnosticsToEveryClient = false
    )

/** Runs against a real sbt: slow, and needs `sbt` on the `PATH`. */
abstract class SbtEndToEndTest(
    sbtVersion: String,
    failedCompile: CompileStatus,
    notFound: String,
    diagnosticsToEveryClient: Boolean
) extends Test[Any]:
  private val buildProperties = s"sbt.version=$sbtVersion\n"
  private val buildSbt = "scalaVersion := \"3.9.0\"\nscalacOptions += \"-Wunused:imports\"\n"
  private val brokenBuildSbt = buildSbt + "notASetting\n"
  private val warned = "import scala.collection.mutable\n\nobject Warned\n"
  private val clean = "object Clean:\n  val number: Int = 1\n"
  private val broken = "object Clean:\n  val number: Int = \"one\"\n"
  private val testBuildSbt = buildSbt +
    "libraryDependencies ++= Seq(\"kyo-test-api\", \"kyo-test-runner\").map(\"io.getkyo\" %% _ % \"1.0.0-RC7\" % Test)\n" +
    "testFrameworks += new TestFramework(\"kyo.test.runner.SbtFramework\")\n" +
    "Test / fork := true\n"
  private val passingTest =
    "import kyo.test.*\n\nclass PassingTest extends Test[Any]:\n  \"passes\" in assert(1 == 1)\n"
  private val failingTest =
    "import kyo.test.*\n\nclass FailingTest extends Test[Any]:\n  \"fails\" in assert(1 == 2, \"one is not two\")\n"

  "connects, compiles and reloads".slow.timeout(10.minutes) in:
    for
      workspace <- project(buildSbt)
      connection <- BspConnection.init(SbtConnector.connect(workspace))
      client <- connection.client
      modules <- client.modules
      sources <- client.sources(modules.map(_.id))
      cleanFile = workspace / "src" / "main" / "scala" / "Clean.scala"
      owner = ModuleSources.moduleOf(cleanFile, modules, sources)
      root = modules.filter(module => !module.isSbtBuild && module.id.uri.endsWith("/Compile"))
      events <- AtomicRef.init(Chunk.empty[CompileProgress])
      _ <- client.compile(root.map(_.id), onProgress = event => events.updateAndGet(_.append(event)).unit)
      afterFirst <- severities(client)
      progress <- events.get
      _ <- write(cleanFile, broken)
      failed <- client.compile(root.map(_.id)).map(_.status)
      afterFailed <- severities(client)
      _ <- write(cleanFile, clean)
      fixed <- client.compile(root.map(_.id)).map(_.status)
      afterFixed <- severities(client)
      _ <- write(workspace / "build.sbt", brokenBuildSbt)
      brokenReload <- Abort.run[ConnectionFailed](connection.importBuild)
      brokenReconnect <- Abort.run[ConnectionFailed](connection.importBuild)
      _ <- write(workspace / "build.sbt", buildSbt)
      _ <- connection.importBuild
      _ <- connection.client
    yield
      assert(root.size == 1, modules.toString)
      assert(modules.exists(_.isSbtBuild), modules.toString)
      assert(owner.map(_.id) == Present(root.head.id), s"$owner\n$sources")
      assert(afterFirst == Map("Warned.scala" -> Chunk(Severity.Warning)), afterFirst.toString)
      assert(progress.nonEmpty, progress.toString)
      assert(failed == failedCompile, failed.toString)
      // sbt clears the warnings of files it did not recompile.
      assert(afterFailed == Map("Clean.scala" -> Chunk(Severity.Error)), afterFailed.toString)
      assert(fixed == CompileStatus.Ok, fixed.toString)
      assert(afterFixed == Map("Warned.scala" -> Chunk(Severity.Warning)), afterFixed.toString)
      val loadError = s"${workspace / "build.sbt"}:3:1: $notFound"
      assert(brokenReload.failure.exists(_.message.contains(loadError)), brokenReload.toString)
      // A reconnect reloads too: sbt still serves the last build that loaded.
      assert(brokenReconnect.failure.exists(_.message.contains(loadError)), brokenReconnect.toString)
    end for

  "a build that fails to load fails the first connect, until import-build after the fix".slow.timeout(10.minutes) in:
    for
      workspace <- project(brokenBuildSbt)
      connection <- BspConnection.init(SbtConnector.connect(workspace))
      failed <- Abort.run[ConnectionFailed](connection.client)
      _ <- write(workspace / "build.sbt", buildSbt)
      _ <- connection.importBuild
      _ <- connection.client
    yield assert(failed.failure.exists(_.message.contains("notASetting")), failed.toString)

  "a warning under -Werror fails the compile with sbt's logged error".slow.timeout(10.minutes) in:
    for
      workspace <- project(buildSbt + "scalacOptions += \"-Werror\"\n")
      client <- BspConnection.init(SbtConnector.connect(workspace)).map(_.client)
      modules <- client.modules
      root = modules.filter(module => !module.isSbtBuild && module.id.uri.endsWith("/Compile")).map(_.id)
      compiled <- client.compile(root)
    yield assert(
      compiled == Compiled(failedCompile, loggedErrors = Chunk("No warnings can be incurred under -Werror")),
      compiled.toString
    )

  "runs test classes and reads their JUnit reports".slow.timeout(10.minutes) in:
    for
      workspace <- project(testBuildSbt)
      testFolder = workspace / "src" / "test" / "scala"
      _ <- write(testFolder / "PassingTest.scala", passingTest)
      _ <- write(testFolder / "FailingTest.scala", failingTest)
      _ <- write(testFolder / "Helper.scala", "object Helper\n")
      client <- BspConnection.init(SbtConnector.connect(workspace)).map(_.client)
      modules <- client.modules
      tests = modules.filter(_.isTest).map(_.id)
      start <- Clock.now
      passing <- client.test(tests.map(TestClasses(_, Chunk("PassingTest"))))
      failing <- client.test(tests.map(TestClasses(_, Chunk("FailingTest"))))
      everyTest <- client.test(tests.map(TestClasses(_, Chunk("*"))))
      helper <- client.test(tests.map(TestClasses(_, Chunk("Helper"))))
      folders <- client.outputPaths(tests).map(_.map(_ / "test-reports"))
      failures <- Kyo.foreach(folders)(folder => JUnitReport.read(folder / "TEST-FailingTest.xml"))
      written <- Path.runReadOnly:
        Kyo.foreach(folders): folder =>
          Kyo.foreach(Chunk("PassingTest", "Helper"))(name =>
            JUnitReport.writtenSince(folder / s"TEST-$name.xml", start)
          )
    yield
      assert(tests.size == 1, modules.toString)
      assert(passing.status == TestStatus.Passed, passing.toString)
      val errors = failing.log.filter(_.level == LogLevel.Error).map(_.message)
      assert(failing.status == TestStatus.Failed && errors.exists(_.trim == "FailingTest"), failing.toString)
      assert(everyTest.status == TestStatus.Failed, everyTest.toString)
      // sbt passes a class that isn't a test, and writes it no report.
      assert(helper.status == TestStatus.Passed, helper.toString)
      assert(written == Chunk(Chunk(true, false)), written.toString)
      val message =
        "java.lang.AssertionError: \"fails\" in assert(1 == 2, \"one is not two\")\n// message: one is not two"
      assert(failures == Chunk(Chunk(FailedTest("FailingTest", "fails", message))), failures.toString)
    end for

  "two clients on one sbt server".slow.timeout(10.minutes) in:
    for
      workspace <- project(buildSbt)
      cleanFile = workspace / "src" / "main" / "scala" / "Clean.scala"
      first <- BspConnection.init(SbtConnector.connect(workspace)).map(_.client)
      second <- BspConnection.init(SbtConnector.connect(workspace)).map(_.client)
      modules <- first.modules
      root = modules.filter(module => !module.isSbtBuild && module.id.uri.endsWith("/Compile")).map(_.id)
      _ <- first.compile(root)
      // The other client's notifications are not ordered with this client's reply.
      _ <- Async.sleep(3.seconds)
      secondAfterFirsts <- severities(second)
      _ <- write(cleanFile, broken)
      _ <- second.compile(root)
      _ <- write(cleanFile, clean)
      _ <- first.compile(root)
      _ <- Async.sleep(3.seconds)
      secondAfterFix <- severities(second)
      concurrent <- Async.zip(first.compile(root).map(_.status), second.compile(root).map(_.status))
      ownCompile <- second.compile(root).map(_.status)
      secondAfterOwn <- severities(second)
    yield
      val warned = Map("Warned.scala" -> Chunk(Severity.Warning))
      if diagnosticsToEveryClient then
        assert(secondAfterFirsts == warned, secondAfterFirsts.toString)
        assert(secondAfterFix == warned, secondAfterFix.toString)
      else
        assert(secondAfterFirsts == Map.empty, secondAfterFirsts.toString)
        // The fix compiled for the first client only, so the second keeps a stale error.
        assert(secondAfterFix == Map("Clean.scala" -> Chunk(Severity.Error)), secondAfterFix.toString)
      assert(concurrent == (CompileStatus.Ok, CompileStatus.Ok), concurrent.toString)
      // Kometa drops the targets' errors after a successful compile.
      assert(
        ownCompile == CompileStatus.Ok && !secondAfterOwn.values.exists(_.contains(Severity.Error)),
        s"$ownCompile\n$secondAfterOwn"
      )
    end for

  /** A fresh sbt project; its sbt server shuts down when the scope closes. */
  private def project(build: String)(using Frame): Path < (Async & Scope & Abort[FileSystemException]) =
    for
      // sbt reports real paths; macOS temp dirs sit behind a symlink.
      workspace <- Path.run(Path.tempDir("kometa-sbt").map(_.realPath))
      _ <- write(workspace / "project" / "build.properties", buildProperties)
      _ <- write(workspace / "build.sbt", build)
      _ <- write(workspace / "src" / "main" / "scala" / "Warned.scala", warned)
      _ <- write(workspace / "src" / "main" / "scala" / "Clean.scala", clean)
      _ <- Scope.ensure(shutdownServer(workspace))
    yield workspace

  private def shutdownServer(workspace: Path)(using Frame): Unit < Async =
    Abort.run(Command("sbt", "--client", "shutdown").cwd(workspace).stdin("").waitFor).unit

  private def write(file: Path, text: String)(using Frame): Unit < (Sync & Abort[FileSystemException]) =
    Path.run(file.write(text, Path.WriteOptions(createFolders = true)))

  private def severities(client: BspClient)(using Frame): Map[String, Chunk[Severity]] < Sync =
    client.diagnostics.map:
      _.map(file => file.fileUri.split('/').last -> file.diagnostics.map(_.severity)).toMap
end SbtEndToEndTest
