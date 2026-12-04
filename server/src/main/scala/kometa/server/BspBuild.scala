package kometa.server

import kometa.BuildFailure
import kometa.Compiled
import kometa.FileDiagnostics
import kometa.LogLine
import kometa.Module
import kometa.ModuleId
import kometa.ModuleTests
import kometa.Platform
import kometa.Reloading
import kometa.Tested
import kometa.Testing
import kometa.bsp.BspConnection
import kometa.bsp.BuildTargetId
import kometa.bsp.Module as Target
import kometa.bsp.TestClasses
import kyo.*

/** The build as sbt's BSP server answers it. A module's ID is its build target's URI. */
private[server] final class BspBuild(connection: BspConnection) extends Testing with Reloading:
  import BspBuild.failures

  def modules(using Frame): Chunk[Module] < (Async & Abort[BuildFailure]) =
    failures(connection.client.map(_.modules).map(_.map(module)))

  def moduleOf(file: Path, platform: Maybe[Platform])(using Frame): Maybe[Module] < (Async & Abort[BuildFailure]) =
    failures(connection.client.map(_.moduleOf(file, platform)).map(_.map(module)))

  /** Reads every stored diagnostic after the compile. */
  def compile(modules: Chunk[ModuleId], onProgress: String => Unit < Sync)(using
      Frame
  ): (Compiled, Chunk[FileDiagnostics]) < (Async & Abort[BuildFailure]) =
    failures:
      connection.client.map: client =>
        for
          compiled <- client.compile(
            modules.map(target),
            onProgress = event =>
              event.message match
                case Present(message) => onProgress(message)
                case Absent           => Kyo.unit
          )
          diagnostics <- client.diagnostics
        yield (compiled, diagnostics)

  def test(tests: Chunk[ModuleTests], onLog: LogLine => Unit < Sync)(using
      Frame
  ): Tested < (Async & Abort[BuildFailure]) =
    failures(connection.client.map(_.test(tests.map(item => TestClasses(target(item.module), item.classes)), onLog)))

  def outputPaths(modules: Chunk[ModuleId])(using Frame): Chunk[Path] < (Async & Abort[BuildFailure]) =
    failures(connection.client.map(_.outputPaths(modules.map(target))))

  def reload(using Frame): Unit < (Async & Abort[BuildFailure]) = failures(connection.importBuild)

  private def module(target: Target): Module =
    Module(ModuleId(target.id.uri), target.name, target.baseName, target.platform, target.isSbtBuild, target.isTest)

  private def target(module: ModuleId): BuildTargetId = BuildTargetId(module.value)
end BspBuild

private[server] object BspBuild:
  def failures[A](use: A < (Async & Abort[BspTool.Failure]))(using Frame): A < (Async & Abort[BuildFailure]) =
    Abort.recover[BspTool.Failure](failure => Abort.fail(BuildFailure(BspTool.message(failure))))(use)
