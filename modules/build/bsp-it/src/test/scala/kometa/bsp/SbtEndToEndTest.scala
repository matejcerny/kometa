package kometa.bsp

import kyo.*
import kyo.test.*

class Sbt1EndToEndTest
    extends SbtEndToEndTest(
      "1.12.9",
      // sbt 1.x fails the request instead of answering `statusCode: 2`.
      failedCompile = CompileStatus.Failed("(Compile / compileIncremental) Compilation failed"),
      notFound = "not found: value notASetting"
    )

class Sbt2EndToEndTest
    extends SbtEndToEndTest("2.1.0", failedCompile = CompileStatus.Error, notFound = "Not found: notASetting")

/** Runs against a real sbt: slow, and needs `sbt` on the `PATH`. */
abstract class SbtEndToEndTest(sbtVersion: String, failedCompile: CompileStatus, notFound: String) extends Test[Any]:
  private val buildProperties = s"sbt.version=$sbtVersion\n"
  private val buildSbt = "scalaVersion := \"3.9.0\"\nscalacOptions += \"-Wunused:imports\"\n"
  private val brokenBuildSbt = buildSbt + "notASetting\n"
  private val warned = "import scala.collection.mutable\n\nobject Warned\n"
  private val clean = "object Clean:\n  val number: Int = 1\n"
  private val broken = "object Clean:\n  val number: Int = \"one\"\n"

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
      failed <- client.compile(root.map(_.id))
      afterFailed <- severities(client)
      _ <- write(cleanFile, clean)
      fixed <- client.compile(root.map(_.id))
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
