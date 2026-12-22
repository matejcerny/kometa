package kometa.sbt

import kometa.domain.Artifact
import kometa.domain.BuildFailure
import kometa.domain.ClassName
import kometa.domain.CommandStatus
import kometa.domain.CompileStatus
import kometa.domain.Compiled
import kometa.domain.FileDiagnostics
import kometa.domain.FileUri
import kometa.domain.FormatStatus
import kometa.domain.Formatted
import kometa.domain.LogLevel
import kometa.domain.ModuleName
import kometa.domain.ModuleTests
import kometa.domain.Platform
import kometa.domain.Ran
import kometa.domain.ScalaVersion
import kometa.domain.SourceEntry
import kometa.domain.TestStatus
import kometa.domain.Tested
import kometa.domain.Version
import kometa.sbt.domain.ConnectionFailed
import kometa.server.JUnitReport
import kometa.server.domain.FailedTest
import kyo.*
import kyo.internal.Platform as KyoPlatform
import kyo.test.*

class Sbt1ServerBuildEndToEndTest
    extends SbtServerBuildEndToEndTest("1.12.9", loadError = ":6:1: not found: value notASetting")

// sbt 2 reloads a changed build.sbt itself, so the build-targets query fails with sbt's own location.
class Sbt2ServerBuildEndToEndTest
    extends SbtServerBuildEndToEndTest("2.1.0", loadError = ":[1069..1080] L6: Not found: notASetting")

/** Runs against a real sbt: slow, and needs `sbt` on the `PATH`. `loadError` follows build.sbt's path in a failed
  * reload's message.
  */
abstract class SbtServerBuildEndToEndTest(sbtVersion: String, loadError: String) extends Test[Any]:
  // Each test boots its own sbt server; booting several at once overloads the CI runner.
  override def config: RunConfig = super.config.sequential.globallySequential(true)

  // A hung sbt start on Native otherwise holds the CI job for the full limit.
  private val testTimeout: Duration = if KyoPlatform.isNative then 3.minutes else 10.minutes

  private val buildSbt =
    "ThisBuild / scalaVersion := \"3.9.0\"\n\nlazy val lib = project\n\n" +
      "lazy val root = project.in(file(\".\")).aggregate(lib)\n"

  // Line 6 of build.sbt.
  private val brokenBuildSbt = buildSbt + "notASetting\n"

  private val dependentBuildSbt =
    "ThisBuild / scalaVersion := \"3.9.0\"\n\nlazy val lib = project\n\nlazy val app = project.dependsOn(lib)\n\n" +
      "lazy val root = project.in(file(\".\")).aggregate(lib, app)\n"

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

  private val brokenLib = "object Lib:\n  val number: Int = \"one\"\n"

  private val unformattedLib = "object Lib:\n  val number:Int=1\n"

  private val formattedLib = "object Lib:\n  val number: Int = 1\n"

  // Braces, as sbt 1 compiles the build with Scala 2.12.
  private val unformattedExtra = "object Extra {\n  val number:Int=1\n}\n"

  private val formattedExtra = "object Extra {\n  val number: Int = 1\n}\n"

  private val unformattedOther = "object Other {\n  val number:Int=1\n}\n"

  private val formattedOther = "object Other {\n  val number: Int = 1\n}\n"

  // The string literal in `brokenLib`, zero-based.
  private val typeMismatch = Chunk("lib/src/main/scala/Lib.scala:1:20 Error")

  /** What `list-modules` shows of a module: name, base name, platform, and whether it is the build definition. */
  private type Listed = (String, String, Platform, Boolean)

  private val listing: Chunk[Listed] = Chunk(
    ("lib", "lib", Platform.Jvm, false),
    ("lib-test", "lib-test", Platform.Jvm, false),
    ("root", "root", Platform.Jvm, false),
    ("root-build", "root-build", Platform.Jvm, true),
    ("root-test", "root-test", Platform.Jvm, false)
  )

  "a stopped sbt is started once, then lists the build's modules".slow.timeout(testTimeout).ignoredOnNativeMac in:
    for
      workspace <- project
      starts <- AtomicInt.init
      accepted <- AtomicRef.init(Chunk.empty[Path])
      listed <- listDirect(workspace, starts, accepted)
      startCount <- starts.get
      folders <- accepted.get
    yield
      assert(startCount == 1, startCount.toString)
      assert(listed == listing, listed.toString)
      assert(folders.nonEmpty && folders.forall(_.parts.startsWith(workspace.parts)), folders.toString)

  "a running sbt isn't started, and lists the build's modules".slow.timeout(testTimeout).ignoredOnNativeMac in:
    for
      workspace <- project
      _ <- SbtLauncher.start(workspace)
      starts <- AtomicInt.init
      accepted <- AtomicRef.init(Chunk.empty[Path])
      listed <- listDirect(workspace, starts, accepted)
      startCount <- starts.get
    yield
      assert(startCount == 0, startCount.toString)
      assert(listed == listing, listed.toString)

  "over TCP, each connection authenticates and lists the modules".slow.timeout(testTimeout).ignoredOnNativeMac in:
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
      assert(first == listing && second == listing, s"$first\n$second")

  "a file's module, its compile error, and a fix that clears it".slow.timeout(testTimeout).ignoredOnNativeMac in:
    for
      workspace <- project
      file = workspace / "lib" / "src" / "main" / "scala" / "Lib.scala"
      _ <- write(file, brokenLib)
      starts <- AtomicInt.init
      build = SbtServerBuild(workspace, start(workspace, starts), accept = _ => Kyo.unit)
      owner <- build.moduleOf(file, platform = Absent)
      buildOwner <- build.moduleOf(workspace / "build.sbt", platform = Absent)
      broken <- Kyo.foreach(owner.toChunk)(module => build.compile(Chunk(module.id), _ => Kyo.unit))
      _ <- write(file, "object Lib:\n  val number: Int = 1\n")
      fixed <- Kyo.foreach(owner.toChunk)(module => build.compile(Chunk(module.id), _ => Kyo.unit))
    yield
      val owners = Chunk(owner, buildOwner).map(_.map(_.name))
      assert(owners == Chunk(Present("lib"), Present("root-build")), owners.toString)
      val brokenOutcome = broken.map(outcome(workspace))
      assert(brokenOutcome == Chunk((false, typeMismatch)), brokenOutcome.toString)
      val fixedOutcome = fixed.map(outcome(workspace))
      assert(fixedOutcome == Chunk((true, Chunk.empty[String])), fixedOutcome.toString)

  "compiling root skips the broken lib it aggregates".slow.timeout(testTimeout).ignoredOnNativeMac in:
    for
      workspace <- project
      _ <- write(workspace / "lib" / "src" / "main" / "scala" / "Lib.scala", brokenLib)
      starts <- AtomicInt.init
      build = SbtServerBuild(workspace, start(workspace, starts), accept = _ => Kyo.unit)
      modules <- build.modules
      root = modules.filter(_.name == ModuleName("root"))
      rootCompiled <- Kyo.foreach(root)(module => build.compile(Chunk(module.id), _ => Kyo.unit))
      // Proves lib is broken, so root's clean compile means lib was skipped.
      lib = modules.filter(_.name == ModuleName("lib"))
      libCompiled <- Kyo.foreach(lib)(module => build.compile(Chunk(module.id), _ => Kyo.unit))
    yield
      val rootOutcome = rootCompiled.map(outcome(workspace))
      assert(rootOutcome == Chunk((true, Chunk.empty[String])), rootOutcome.toString)
      val libOutcome = libCompiled.map(outcome(workspace))
      assert(libOutcome == Chunk((false, typeMismatch)), libOutcome.toString)

  "a failing command, the same after the fix, and an unknown command".slow.timeout(testTimeout).ignoredOnNativeMac in:
    for
      workspace <- project
      file = workspace / "lib" / "src" / "main" / "scala" / "Lib.scala"
      // A source no other build compiled, so sbt 2 can't reuse a cached failure.
      _ <- write(file, s"object Lib:\n  val number: Int = \"${workspace.name.getOrElse("")}\"\n")
      starts <- AtomicInt.init
      build = SbtServerBuild(workspace, start(workspace, starts), accept = _ => Kyo.unit)
      broken <- build.runCommand("lib/compile", onProgress = _ => Kyo.unit)
      _ <- write(file, "object Lib:\n  val number: Int = 1\n")
      fixed <- build.runCommand("lib/compile", onProgress = _ => Kyo.unit)
      unknown <- build.runCommand("notACommand", onProgress = _ => Kyo.unit)
    yield
      val failed = CommandStatus.Failed("(lib / Compile / compileIncremental) Compilation failed")
      val outcomes = Chunk(broken, fixed, unknown).map((ran, diagnostics) => (ran, located(workspace, diagnostics)))
      val expected = Chunk(
        (Ran(failed, loggedErrors = Chunk.empty), typeMismatch),
        (Ran(CommandStatus.Finished, loggedErrors = Chunk.empty), Chunk.empty[String]),
        (Ran(CommandStatus.Rejected, loggedErrors = Chunk.empty), Chunk.empty[String])
      )
      assert(outcomes == expected, outcomes.toString)

  "an interrupted task reading input is cancelled, freeing sbt".slow.timeout(testTimeout).ignoredOnNativeMac in:
    // Transient, so sbt 2 doesn't cache it.
    val ask = "\n@transient lazy val ask = taskKey[Unit](\"ask\")\n" +
      "root / ask := { IO.touch(baseDirectory.value / \"asking\"); println(scala.io.StdIn.readLine()) }\n"
    for
      workspace <- project
      _ <- write(workspace / "build.sbt", buildSbt + ask)
      starts <- AtomicInt.init
      build = SbtServerBuild(workspace, start(workspace, starts), accept = _ => Kyo.unit)
      asking <- Fiber.init(build.runCommand("root/ask", onProgress = _ => Kyo.unit))
      _ <- Async.timeout(5.minutes)(untilExists(workspace / "asking"))
      interrupted <- asking.interrupt
      next <- Abort.run[Timeout](Async.timeout(1.minute)(build.runCommand("lib/compile", onProgress = _ => Kyo.unit)))
      startCount <- starts.get
    yield
      val status = next.map(_(0).status)
      assert(
        interrupted && status == Result.succeed(CommandStatus.Finished) && startCount == 1,
        s"$interrupted $status $startCount"
      )

  "a lib file and a build file format alone, then the whole workspace".slow.timeout(testTimeout).ignoredOnNativeMac in:
    for
      workspace <- formattable
      lib = workspace / "lib" / "src" / "main" / "scala" / "Lib.scala"
      extra = workspace / "project" / "Extra.scala"
      other = workspace / "project" / "Other.scala"
      _ <- write(lib, unformattedLib)
      _ <- write(extra, unformattedExtra)
      _ <- write(other, unformattedOther)
      starts <- AtomicInt.init
      build = SbtServerBuild(workspace, start(workspace, starts), accept = _ => Kyo.unit)
      file <- build.format(Chunk(lib), onProgress = _ => Kyo.unit)
      afterFile <- Kyo.foreach(Chunk(lib, extra))(read)
      buildFile <- build.format(Chunk(extra), onProgress = _ => Kyo.unit)
      afterBuildFile <- Kyo.foreach(Chunk(extra, other))(read)
      _ <- write(lib, unformattedLib)
      all <- build.formatAll(onProgress = _ => Kyo.unit)
      afterAll <- Kyo.foreach(Chunk(lib, other))(read)
    yield
      val finished = Formatted(FormatStatus.Finished, loggedErrors = Chunk.empty)
      assert(file == finished && buildFile == finished && all == finished, s"$file $buildFile $all")
      assert(afterFile == Chunk(formattedLib, unformattedExtra), afterFile.toString)
      assert(afterBuildFile == Chunk(formattedExtra, unformattedOther), afterBuildFile.toString)
      assert(afterAll == Chunk(formattedLib, formattedOther), afterAll.toString)

  "without sbt-scalafmt, formatting reports the plugin missing".slow.timeout(testTimeout).ignoredOnNativeMac in:
    for
      workspace <- project
      lib = workspace / "lib" / "src" / "main" / "scala" / "Lib.scala"
      _ <- write(lib, unformattedLib)
      starts <- AtomicInt.init
      build = SbtServerBuild(workspace, start(workspace, starts), accept = _ => Kyo.unit)
      file <- build.format(Chunk(lib), onProgress = _ => Kyo.unit)
      all <- build.formatAll(onProgress = _ => Kyo.unit)
      text <- read(lib)
    yield
      val missing = Formatted(FormatStatus.PluginMissing, loggedErrors = Chunk.empty)
      assert(file == missing && all == missing && text == unformattedLib, s"$file $all $text")

  "test runs, their logged errors, and their JUnit reports".slow.timeout(testTimeout).ignoredOnNativeMac in:
    val classes = Chunk(Chunk(ClassName("PassingTest")), Chunk(ClassName("FailingTest")), Chunk(ClassName.All))
    for
      workspace <- project
      testFolder = workspace / "lib" / "src" / "test" / "scala"
      _ <- write(workspace / "build.sbt", testBuildSbt)
      _ <- write(testFolder / "PassingTest.scala", passingTest)
      _ <- write(testFolder / "FailingTest.scala", failingTest)
      starts <- AtomicInt.init
      build = SbtServerBuild(workspace, start(workspace, starts), accept = _ => Kyo.unit)
      tests <- build.modules.map(_.filter(module => module.isTest && module.name == ModuleName("lib-test")))
      runs <- Kyo.foreach(classes): names =>
        build.test(tests.map(module => ModuleTests(module.id, names)), onLog = _ => Kyo.unit)
      folders <- build.outputPaths(tests.map(_.id))
      failures <- Kyo.foreach(folders)(folder => JUnitReport.read(folder / "test-reports" / "TEST-FailingTest.xml"))
    yield
      assert(tests.size == 1, tests.toString)
      val outcomes = runs.map(errors)
      assert(
        outcomes.map(_(0)) == Chunk(TestStatus.Passed, TestStatus.Failed, TestStatus.Failed),
        outcomes.toString
      )
      assert(outcomes(0)(1).isEmpty && outcomes(1)(1).exists(_.trim == "FailingTest"), outcomes.toString)
      val message =
        "java.lang.AssertionError: \"fails\" in assert(1 == 2, \"one is not two\")\n// message: one is not two"
      assert(failures == Chunk(Chunk(FailedTest(ClassName("FailingTest"), "fails", message))), failures.toString)
    end for

  "a reload, a broken build's error, the fix and the module sources".slow.timeout(testTimeout).ignoredOnNativeMac in:
    for
      workspace <- project
      starts <- AtomicInt.init
      build = SbtServerBuild(workspace, start(workspace, starts), accept = _ => Kyo.unit)
      // The first only starts sbt, the second reloads it.
      _ <- build.reload
      _ <- build.reload
      sources <- build.scalaSources
      _ <- write(workspace / "build.sbt", brokenBuildSbt)
      broken <- Abort.run[BuildFailure](build.reload)
      lastGood <- Abort.run[BuildFailure](build.modules)
      _ <- write(workspace / "build.sbt", buildSbt)
      fixed <- Abort.run[BuildFailure](build.reload)
      startCount <- starts.get
    yield
      assert(startCount == 1, startCount.toString)
      val libSources = SourceEntry(workspace / "lib" / "src" / "main" / "scala", isDirectory = true, generated = false)
      assert(
        sources.map(_.scalaVersion).distinct == Chunk(ScalaVersion("3.9.0")) && sources.exists(_.entries.contains(libSources)),
        sources.toString
      )
      assert(broken.failure.exists(_.message.contains(s"${workspace / "build.sbt"}$loadError")), broken.toString)
      assert(lastGood.isSuccess, lastGood.toString)
      assert(fixed.isSuccess, fixed.toString)

  "the sources jars of the modules' dependencies, each once, without the sbt build's".slow
    .timeout(testTimeout)
    .ignoredOnNativeMac in:
    for
      workspace <- project
      _ <- write(workspace / "build.sbt", testBuildSbt)
      starts <- AtomicInt.init
      jars <- SbtServerBuild(workspace, start(workspace, starts), accept = _ => Kyo.unit).sourcesJars
    yield
      val kyoTest = jars.filter(_.artifact == Artifact("kyo-test-api_3")).map(_.version)
      assert(kyoTest == Chunk(Present(Version("1.0.0-RC7"))), jars.toString)
      assert(jars.map(_.path).distinct == jars.map(_.path), jars.toString)
      assert(!jars.exists(_.artifact == Artifact("sbt")), jars.toString)

  "each module's class folder, holding its .tasty files, is on the classpath of the modules depending on it".slow
    .timeout(testTimeout)
    .ignoredOnNativeMac in:
    for
      workspace <- project
      _ <- write(workspace / "build.sbt", dependentBuildSbt)
      _ <- write(workspace / "lib" / "src" / "main" / "scala" / "Lib.scala", formattedLib)
      starts <- AtomicInt.init
      build = SbtServerBuild(workspace, start(workspace, starts), accept = _ => Kyo.unit)
      classpaths <- build.classpaths
      lib = classpaths.filter(_.module.name == ModuleName("lib"))
      _ <- build.compile(lib.map(_.module.id), onProgress = _ => Kyo.unit)
      tasty <- Kyo.foreach(lib)(compiled => Path.runReadOnly((compiled.classFolder / "Lib.tasty").exists))
    yield
      val names = classpaths.map(_.module.name.value).sorted
      assert(names == Chunk("app", "app-test", "lib", "lib-test", "root", "root-test"), names.toString)
      val owners = classpaths.map(classpath => classpath.classFolder -> classpath.module.name.value).toMap
      // sbt 2 lists a module's own class folder and its dependencies' in either order.
      def onClasspath(name: String): Chunk[Set[String]] =
        classpaths.filter(_.module.name.value == name).map(_.classpath.flatMap(owners.get).toSet)
      assert(onClasspath("app") == Chunk(Set("app", "lib")) && onClasspath("lib") == Chunk(Set("lib")), classpaths.toString)
      val libraries = classpaths.flatMap(_.classpath.flatMap(_.name.toChunk)).distinct
      assert(libraries.contains("scala3-library_3-3.9.0.jar"), libraries.toString)
      assert(tasty == Chunk(true), lib.toString)

  "a broken build fails to start, and a reload after the fix loads it".slow.timeout(testTimeout).ignoredOnNativeMac in:
    for
      workspace <- project
      _ <- write(workspace / "build.sbt", brokenBuildSbt)
      starts <- AtomicInt.init
      build = SbtServerBuild(workspace, start(workspace, starts), accept = _ => Kyo.unit)
      broken <- Abort.run[BuildFailure](build.modules)
      _ <- write(workspace / "build.sbt", buildSbt)
      fixed <- Abort.run[BuildFailure](build.reload)
      listed <- Abort.run[BuildFailure](build.modules.map(_.map(_.name).sorted))
    yield
      assert(broken.failure.exists(_.message.contains("notASetting")), broken.toString)
      assert(fixed.isSuccess, fixed.toString)
      assert(listed == Result.succeed(listing.map(_(0))), listed.toString)

  /** The run's status and its error lines. */
  private def errors(tested: Tested): (TestStatus, Chunk[String]) =
    (tested.status, tested.log.filter(_.level == LogLevel.Error).map(_.message))

  /** Whether the compile succeeded, and each diagnostic's file under `workspace`, zero-based start and severity. */
  private def outcome(
      workspace: Path
  )(compiled: Compiled, diagnostics: Chunk[FileDiagnostics]): (Boolean, Chunk[String]) =
    (compiled.status == CompileStatus.Ok, located(workspace, diagnostics))

  /** Each diagnostic's file under `workspace`, zero-based start and severity. */
  private def located(workspace: Path, diagnostics: Chunk[FileDiagnostics]): Chunk[String] =
    for
      file <- diagnostics
      path = FileUri
        .toPath(file.fileUri)
        .fold(file.fileUri.value): path =>
          if path.parts.startsWith(workspace.parts) then path.parts.drop(workspace.parts.size).mkString("/")
          else path.toString
      diagnostic <- file.diagnostics
    yield s"$path:${diagnostic.start.line}:${diagnostic.start.character} ${diagnostic.severity}"

  private def listDirect(workspace: Path, starts: AtomicInt, accepted: AtomicRef[Chunk[Path]])(using
      Frame
  ): Chunk[Listed] < (Async & Abort[BuildFailure]) =
    SbtServerBuild(workspace, start(workspace, starts), accept = folders => accepted.set(folders)).modules.map:
      modules => modules.map(module => (module.name.value, module.baseName, module.platform, module.isSbtBuild)).sortBy(_(0))

  private def start(workspace: Path, starts: AtomicInt)(using Frame): Unit < (Async & Abort[BuildFailure]) =
    starts.incrementAndGet.andThen(
      Abort.recover[ConnectionFailed](failed => Abort.fail(BuildFailure(failed.message)))(SbtLauncher.start(workspace))
    )

  /** A fresh sbt project; its sbt server shuts down when the scope closes. */
  private def project(using Frame): Path < (Async & Scope & Abort[FileSystemException]) =
    for
      // sbt reports real paths; macOS temp dirs sit behind a symlink.
      workspace <- Path.run(Path.tempDir("kometa-sbt").map(_.realPath))
      _ <- write(workspace / "project" / "build.properties", s"sbt.version=$sbtVersion\n")
      _ <- write(workspace / "build.sbt", buildSbt)
      _ <- Scope.ensure(Abort.run(Command("sbt", "--client", "shutdown").cwd(workspace).stdin("").waitFor).unit)
    yield workspace

  /** A `project` with sbt-scalafmt and a `.scalafmt.conf`. */
  private def formattable(using Frame): Path < (Async & Scope & Abort[FileSystemException]) =
    for
      workspace <- project
      _ <- write(workspace / "project" / "plugins.sbt", "addSbtPlugin(\"org.scalameta\" % \"sbt-scalafmt\" % \"2.6.2\")\n")
      _ <- write(workspace / ".scalafmt.conf", "version = 3.11.5\nrunner.dialect = scala3\n")
    yield workspace

  private def read(file: Path)(using Frame): String < (Sync & Abort[FileSystemException]) =
    Path.runReadOnly(file.read)

  private def untilExists(file: Path)(using Frame): Unit < (Async & Abort[FileSystemException]) =
    Path.runReadOnly(file.exists).map: exists =>
      if exists then Kyo.unit else Async.sleep(100.millis).andThen(untilExists(file))

  private def write(file: Path, text: String)(using Frame): Unit < (Sync & Abort[FileSystemException]) =
    Path.run(file.write(text, Path.WriteOptions(createFolders = true)))
end SbtServerBuildEndToEndTest
