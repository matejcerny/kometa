package kometa.bsp

import kyo.*
import kyo.test.*

/** Runs against a real sbt: slow, and needs `sbt` on the `PATH`. */
class SbtEndToEndTest extends Test[Any]:
  private val buildProperties = "sbt.version=1.12.9\n"
  private val buildSbt = "scalaVersion := \"3.9.0\"\nscalacOptions += \"-Wunused:imports\"\n"
  private val brokenBuildSbt = buildSbt + "notASetting\n"
  private val warned = "import scala.collection.mutable\n\nobject Warned\n"
  private val clean = "object Clean:\n  val number: Int = 1\n"
  private val broken = "object Clean:\n  val number: Int = \"one\"\n"

  "connects, compiles and reloads".slow.timeout(10.minutes) in {
    for
      workspace <- project(buildSbt)
      connection <- BspConnection.init(SbtConnector.connect(workspace).map(logged), workspace)
      client <- connection.client
      modules <- client.modules
      sources <- client.sources(modules.map(_.id))
      cleanFile = workspace / "src" / "main" / "scala" / "Clean.scala"
      owner = ModuleSources.moduleOf(cleanFile, modules, sources)
      root = modules.filter(module => !module.isSbtBuild && module.id.uri.endsWith("/Compile"))
      events <- AtomicRef.init(Chunk.empty[CompileProgress])
      _ <- Console.printLineErr(s"KOMETA modules=$modules sources=$sources")
      first <- Abort.run[JsonRpcError | Closed](
        client.compile(root.map(_.id), onProgress = event => events.updateAndGet(_.append(event)).unit)
      )
      _ <- Console.printLineErr(s"KOMETA first=$first")
      afterFirst <- severities(client)
      progress <- events.get
      _ <- write(cleanFile, broken)
      failed <- Abort.run[JsonRpcError | Closed](client.compile(root.map(_.id)))
      _ <- Console.printLineErr(s"KOMETA failed=$failed")
      afterFailed <- severities(client)
      _ <- write(cleanFile, clean)
      fixed <- Abort.run[JsonRpcError | Closed](client.compile(root.map(_.id)))
      _ <- Console.printLineErr(s"KOMETA fixed=$fixed")
      afterFixed <- severities(client)
      _ <- write(workspace / "build.sbt", brokenBuildSbt)
      brokenReload <- Abort.run(connection.importBuild)
      _ <- Console.printLineErr(s"KOMETA reload=$brokenReload")
      brokenReconnect <- Abort.run[ConnectionFailed](connection.importBuild)
      _ <- Console.printLineErr(s"KOMETA reconnect=$brokenReconnect")
      _ <- write(workspace / "build.sbt", buildSbt)
      _ <- connection.importBuild
      _ <- connection.client
    yield
      assert(
        false,
        s"first=$first\nafterFirst=$afterFirst\nfailed=$failed\nafterFailed=$afterFailed\nfixed=$fixed\nafterFixed=$afterFixed\nprogress=$progress\nreload=$brokenReload\nmodules=$modules\nsources=$sources"
      )
      assert(root.size == 1, modules.toString)
      assert(modules.exists(_.isSbtBuild), modules.toString)
      assert(owner.map(_.id) == Present(root.head.id), s"$owner\n$sources")
      assert(afterFirst == Map("Warned.scala" -> Chunk(Severity.Warning)), afterFirst.toString)
      assert(progress.nonEmpty, progress.toString)
      assert(failed.toString.contains("Error"))
      assert(
        afterFailed == Map("Warned.scala" -> Chunk(Severity.Warning), "Clean.scala" -> Chunk(Severity.Error)),
        afterFailed.toString
      )
      assert(fixed.toString.contains("Ok"))
      assert(afterFixed == Map("Warned.scala" -> Chunk(Severity.Warning)), afterFixed.toString)
      assert(brokenReload.failure.exists(_.message.contains("notASetting")), brokenReload.toString)
    end for
  }

  "a build that fails to load fails the first connect, until import-build after the fix".slow.timeout(10.minutes) in {
    for
      workspace <- project(brokenBuildSbt)
      connection <- BspConnection.init(SbtConnector.connect(workspace).map(logged), workspace)
      failed <- Abort.run(connection.client)
      _ <- Console.printLineErr(s"KOMETA firstConnect=$failed")
      _ <- write(workspace / "build.sbt", buildSbt)
      _ <- connection.importBuild
      _ <- connection.client
    yield assert(failed.failure.exists(_.message.contains("notASetting")), failed.toString)
  }

  private def logged(transport: JsonRpcTransport): JsonRpcTransport =
    new JsonRpcTransport:
      def send(envelope: JsonRpcEnvelope)(using Frame) =
        Console.printLineErr(s"KOMETA >> $envelope").andThen(transport.send(envelope))
      def incoming(using Frame) = transport.incoming.tap(envelope =>
        envelope match
          case JsonRpcNotification(method, _, _) if method.startsWith("build/task") => ()
          case other => Console.printLineErr(s"KOMETA << $other")
      )
      def close(using Frame) = transport.close

  "C: sbt.json present, broken build, no server".slow.timeout(10.minutes) in {
    for
      workspace <- project(buildSbt)
      _ <- Command("sbt", "bspConfig")
        .cwd(workspace)
        .stdin("")
        .redirectErrorStream(true)
        .textWithExitCode
        .map(out => Console.printLineErr(s"KOMETA C bspConfig=$out"))
      _ <- write(workspace / "build.sbt", brokenBuildSbt)
      connection <- BspConnection.init(SbtConnector.connect(workspace).map(logged), workspace)
      failed <- Abort.run[ConnectionFailed](connection.client)
      _ <- Console.printLineErr(s"KOMETA C firstConnect=$failed")
      modules <- Abort.run[Any](failed.toMaybe.fold(Kyo.unit.map(_ => Chunk.empty[Module]))(_.modules))
      _ <- Console.printLineErr(s"KOMETA C modules=$modules")
    yield assert(failed.failure.exists(_.message.contains("notASetting")), failed.toString)
  }

  /** A fresh sbt project; its sbt server shuts down when the scope closes. */
  private def project(build: String)(using Frame): Path < (Async & Scope & Abort[FileSystemException]) =
    for
      workspace <- Path.run(Path.tempDir("kometa-sbt"))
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
    client.diagnostics.map(files =>
      files.map(file => file.fileUri.split('/').last -> file.diagnostics.map(_.severity)).toMap
    )
end SbtEndToEndTest
