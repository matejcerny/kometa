package kometa.sbt

import kometa.BuildFailure
import kometa.CompileStatus
import kometa.Compiled
import kometa.FileDiagnostics
import kometa.LogLevel
import kometa.ModuleTests
import kometa.Platform
import kometa.TestStatus
import kometa.Tested
import kometa.bsp.BspClient
import kometa.bsp.BspConnection
import kometa.bsp.Module
import kometa.bsp.ConnectionFailed
import kometa.bsp.SbtConnector
import kometa.bsp.SbtLauncher
import kometa.bsp.TestClasses
import kyo.*
import kyo.test.*

class Sbt1ServerBuildEndToEndTest extends SbtServerBuildEndToEndTest("1.12.9")

class Sbt2ServerBuildEndToEndTest extends SbtServerBuildEndToEndTest("2.1.0")

/** Runs against a real sbt: slow, and needs `sbt` on the `PATH`. */
abstract class SbtServerBuildEndToEndTest(sbtVersion: String) extends Test[Any]:
  // Each test boots its own sbt server.
  override def config: RunConfig = super.config.sequential

  private val buildSbt =
    "ThisBuild / scalaVersion := \"3.9.0\"\n\nlazy val lib = project\n\nlazy val root = project.in(file(\".\")).aggregate(lib)\n"

  private val testBuildSbt =
    "ThisBuild / scalaVersion := \"3.9.0\"\n\nlazy val lib = project.settings(\n" +
      "  libraryDependencies ++= Seq(\"kyo-test-api\", \"kyo-test-runner\")" +
      ".map(\"io.getkyo\" %% _ % \"1.0.0-RC7\" % Test),\n" +
      "  testFrameworks += new TestFramework(\"kyo.test.runner.SbtFramework\"),\n" +
      "  Test / fork := true\n)\n\nlazy val root = project.in(file(\".\")).aggregate(lib)\n"

  private val passingTest =
    "import kyo.test.*\n\nclass PassingTest extends Test[Any]:\n  \"passes\" in assert(1 == 1)\n"

  private val failingTest =
    "import kyo.test.*\n\nclass FailingTest extends Test[Any]:\n  \"fails\" in assert(1 == 2, \"one is not two\")\n"

  /** What `list-modules` shows of a module: name, base name, platform, and whether it is the build definition. */
  private type Listed = (String, String, Platform, Boolean)

  "a stopped sbt is started once, then lists what BSP lists".slow.timeout(10.minutes).ignoredOnNativeMac in:
    for
      workspace <- project
      starts <- AtomicInt.init
      accepted <- AtomicRef.init(Chunk.empty[Path])
      direct <- listDirect(workspace, starts, accepted)
      bsp <- listBsp(workspace)
      startCount <- starts.get
      folders <- accepted.get
    yield
      assert(startCount == 1, startCount.toString)
      sameListing(direct, bsp)
      assert(folders.nonEmpty && folders.forall(_.parts.startsWith(workspace.parts)), folders.toString)

  "a running sbt isn't started, and lists what BSP lists".slow.timeout(10.minutes).ignoredOnNativeMac in:
    for
      workspace <- project
      // The BSP connect starts sbt.
      bsp <- listBsp(workspace)
      starts <- AtomicInt.init
      accepted <- AtomicRef.init(Chunk.empty[Path])
      direct <- listDirect(workspace, starts, accepted)
      startCount <- starts.get
      folders <- accepted.get
    yield
      assert(startCount == 0, startCount.toString)
      sameListing(direct, bsp)
      assert(folders.nonEmpty && folders.forall(_.parts.startsWith(workspace.parts)), folders.toString)

  "over TCP, each connection authenticates and lists the modules".slow.timeout(10.minutes).ignoredOnNativeMac in:
    for
      workspace <- project
      _ <- write(workspace / "build.sbt", buildSbt + "\nGlobal / serverConnectionType := ConnectionType.Tcp\n")
      starts <- AtomicInt.init
      accepted <- AtomicRef.init(Chunk.empty[Path])
      // sbt replaces the token the first listing used.
      first <- listDirect(workspace, starts, accepted)
      second <- listDirect(workspace, starts, accepted)
      active <- Path.runReadOnly((workspace / "project" / "target" / "active.json").read)
      startCount <- starts.get
    yield
      assert(active.contains("\"tcp://") && active.contains("tokenfilePath"), active)
      assert(startCount == 1, startCount.toString)
      sameListing(first, second)

  "a file's module and its compile errors match BSP's, and a fix clears them".slow
    .timeout(10.minutes)
    .ignoredOnNativeMac in:
    for
      workspace <- project
      file = workspace / "lib" / "src" / "main" / "scala" / "Lib.scala"
      _ <- write(file, "object Lib:\n  val number: Int = \"one\"\n")
      starts <- AtomicInt.init
      direct = SbtServerBuild(workspace, start(workspace, starts), accept = _ => Kyo.unit)
      directOwner <- direct.moduleOf(file, platform = Absent)
      directBuildOwner <- direct.moduleOf(workspace / "build.sbt", platform = Absent)
      directBroken <- Kyo.foreach(directOwner.toChunk)(owner => direct.compile(Chunk(owner.id), _ => Kyo.unit))
      client <- BspConnection.init(SbtConnector.connect(workspace)).map(_.client)
      bspOwner <- client.moduleOf(file, platform = Absent)
      bspBuildOwner <- client.moduleOf(workspace / "build.sbt", platform = Absent)
      bspBroken <- Kyo.foreach(bspOwner.toChunk)(compileBsp(client, _))
      _ <- write(file, "object Lib:\n  val number: Int = 1\n")
      directFixed <- Kyo.foreach(directOwner.toChunk)(owner => direct.compile(Chunk(owner.id), _ => Kyo.unit))
      bspFixed <- Kyo.foreach(bspOwner.toChunk)(compileBsp(client, _))
    yield
      val owners = Chunk(directOwner, directBuildOwner, bspOwner, bspBuildOwner).map(_.map(_.name))
      assert(owners.take(2) == owners.drop(2) && owners.head == Present("lib"), owners.toString)
      val broken = Chunk(directBroken, bspBroken).map(_.map(outcome))
      assert(broken(0) == broken(1) && broken(0).exists(!_(0)), broken.toString)
      assert(broken(0).exists(_(1).nonEmpty), broken.toString)
      val fixed = Chunk(directFixed, bspFixed).map(_.map(outcome))
      assert(fixed.forall(_ == Chunk((true, Chunk.empty[String]))), fixed.toString)

  "test runs, their logged errors and the output paths match BSP's".slow.timeout(10.minutes).ignoredOnNativeMac in:
    val classes = Chunk(Chunk("PassingTest"), Chunk("FailingTest"), Chunk("*"))
    for
      workspace <- project
      testFolder = workspace / "lib" / "src" / "test" / "scala"
      _ <- write(workspace / "build.sbt", testBuildSbt)
      _ <- write(testFolder / "PassingTest.scala", passingTest)
      _ <- write(testFolder / "FailingTest.scala", failingTest)
      starts <- AtomicInt.init
      direct = SbtServerBuild(workspace, start(workspace, starts), accept = _ => Kyo.unit)
      directTests <- direct.modules.map(_.filter(module => module.isTest && module.name == "lib-test"))
      directRuns <- Kyo.foreach(classes): names =>
        direct.test(directTests.map(module => ModuleTests(module.id, names)), onLog = _ => Kyo.unit)
      directPaths <- direct.outputPaths(directTests.map(_.id))
      client <- BspConnection.init(SbtConnector.connect(workspace)).map(_.client)
      bspTests <- client.modules.map(_.filter(module => module.isTest && module.name == "lib-test"))
      bspRuns <- Kyo.foreach(classes)(names => client.test(bspTests.map(module => TestClasses(module.id, names))))
      bspPaths <- client.outputPaths(bspTests.map(_.id))
    yield
      assert(directTests.size == 1 && bspTests.size == 1, s"$directTests $bspTests")
      val directErrors = directRuns.map(errors)
      val bspErrors = bspRuns.map(errors)
      assert(directErrors == bspErrors, s"direct: $directErrors\nBSP: $bspErrors")
      val (failingStatus, failingErrors) = directErrors(1)
      assert(failingStatus == TestStatus.Failed && failingErrors.exists(_.trim == "FailingTest"), directErrors.toString)
      assert(directPaths == bspPaths && directPaths.size == 1, s"$directPaths $bspPaths")
    end for

  "a reload, a broken build's error, the fix and the module sources match BSP's".slow
    .timeout(10.minutes)
    .ignoredOnNativeMac in:
    for
      workspace <- project
      starts <- AtomicInt.init
      direct = SbtServerBuild(workspace, start(workspace, starts), accept = _ => Kyo.unit)
      // The first only starts sbt, the second reloads it.
      _ <- direct.reload
      _ <- direct.reload
      directSources <- direct.scalaSources
      connection <- BspConnection.init(SbtConnector.connect(workspace))
      bspSources <- connection.client.map(_.scalaSources)
      _ <- write(workspace / "build.sbt", buildSbt + "notASetting\n")
      // BSP first: sbt 1.x also sends the direct reload's errors to the BSP client, which then leaves them out.
      bspBroken <- Abort.run[ConnectionFailed](connection.importBuild)
      directBroken <- Abort.run[BuildFailure](direct.reload)
      lastGood <- Abort.run[BuildFailure](direct.modules)
      _ <- write(workspace / "build.sbt", buildSbt)
      directFixed <- Abort.run[BuildFailure](direct.reload)
      bspFixed <- Abort.run[ConnectionFailed](connection.importBuild)
      startCount <- starts.get
    yield
      assert(startCount == 1, startCount.toString)
      assert(directSources == bspSources && directSources.nonEmpty, s"direct: $directSources\nBSP: $bspSources")
      val broken = (directBroken.failure.map(_.message), bspBroken.failure.map(_.message))
      assert(broken(0) == broken(1) && broken(0).exists(_.contains(s"${workspace / "build.sbt"}:")), broken.toString)
      assert(lastGood.isSuccess, lastGood.toString)
      assert(directFixed.isSuccess && bspFixed.isSuccess, s"$directFixed $bspFixed")

  /** The run's status and its error lines. */
  private def errors(tested: Tested): (TestStatus, Chunk[String]) =
    (tested.status, tested.log.filter(_.level == LogLevel.Error).map(_.message))

  /** Whether the compile succeeded, and each diagnostic's file, start and severity. */
  private def outcome(compiled: Compiled, diagnostics: Chunk[FileDiagnostics]): (Boolean, Chunk[String]) =
    val located =
      for
        file <- diagnostics
        diagnostic <- file.diagnostics
      yield s"${file.fileUri}:${diagnostic.start.line}:${diagnostic.start.character} ${diagnostic.severity}"
    (compiled.status == CompileStatus.Ok, located)

  private def compileBsp(client: BspClient, module: Module)(using
      Frame
  ): (Compiled, Chunk[FileDiagnostics]) < (Async & Abort[JsonRpcError | Closed]) =
    client.compile(Chunk(module.id)).map(compiled => client.diagnostics.map((compiled, _)))

  private def sameListing(direct: Chunk[Listed], bsp: Chunk[Listed])(using AssertScope): Unit =
    val names = direct.map(_(0))
    assert(names.contains("lib") && names.contains("root") && direct.exists(_(3)), direct.toString)
    assert(direct == bsp, s"direct: $direct\nBSP: $bsp")

  private def listDirect(workspace: Path, starts: AtomicInt, accepted: AtomicRef[Chunk[Path]])(using
      Frame
  ): Chunk[Listed] < (Async & Abort[BuildFailure]) =
    SbtServerBuild(workspace, start(workspace, starts), accept = folders => accepted.set(folders)).modules.map:
      modules => modules.map(module => (module.name, module.baseName, module.platform, module.isSbtBuild)).sortBy(_(0))

  private def start(workspace: Path, starts: AtomicInt)(using Frame): Unit < (Async & Abort[BuildFailure]) =
    starts.incrementAndGet.andThen(
      Abort.recover[ConnectionFailed](failed => Abort.fail(BuildFailure(failed.message)))(SbtLauncher.start(workspace))
    )

  private def listBsp(workspace: Path)(using Frame): Chunk[Listed] < (Async & Scope & Abort[Any]) =
    for
      client <- BspConnection.init(SbtConnector.connect(workspace)).map(_.client)
      modules <- client.modules
    yield modules.map(module => (module.name, module.baseName, module.platform, module.isSbtBuild)).sortBy(_(0))

  /** A fresh sbt project; its sbt server shuts down when the scope closes. */
  private def project(using Frame): Path < (Async & Scope & Abort[FileSystemException]) =
    for
      // sbt reports real paths; macOS temp dirs sit behind a symlink.
      workspace <- Path.run(Path.tempDir("kometa-sbt").map(_.realPath))
      _ <- write(workspace / "project" / "build.properties", s"sbt.version=$sbtVersion\n")
      _ <- write(workspace / "build.sbt", buildSbt)
      _ <- Scope.ensure(Abort.run(Command("sbt", "--client", "shutdown").cwd(workspace).stdin("").waitFor).unit)
    yield workspace

  private def write(file: Path, text: String)(using Frame): Unit < (Sync & Abort[FileSystemException]) =
    Path.run(file.write(text, Path.WriteOptions(createFolders = true)))
end SbtServerBuildEndToEndTest
