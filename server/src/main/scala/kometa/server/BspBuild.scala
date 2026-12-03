package kometa.server

import kometa.Build
import kometa.BuildFailure
import kometa.Compiled
import kometa.FileDiagnostics
import kometa.Module
import kometa.ModuleId
import kometa.bsp.BspConnection
import kometa.bsp.BuildTargetId
import kyo.*

/** The build as sbt's BSP server answers it. A module's ID is its build target's URI. */
private[server] final class BspBuild(connection: BspConnection) extends Build:
  def modules(using Frame): Chunk[Module] < (Async & Abort[BuildFailure]) =
    failures(
      connection.client
        .map(_.modules)
        .map(_.map(module =>
          Module(ModuleId(module.id.uri), module.name, module.baseName, module.platform, module.isSbtBuild)
        ))
    )

  def compile(modules: Chunk[ModuleId], onProgress: String => Unit < Sync)(using
      Frame
  ): (Compiled, Chunk[FileDiagnostics]) < (Async & Abort[BuildFailure]) =
    failures(
      connection.client.map(Compile.compile(_, onProgress, modules.map(module => BuildTargetId(module.value))))
    )

  private def failures[A](use: A < (Async & Abort[BspTool.Failure]))(using Frame): A < (Async & Abort[BuildFailure]) =
    Abort.recover[BspTool.Failure](failure => Abort.fail(BuildFailure(BspTool.message(failure))))(use)
