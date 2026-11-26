package kometa.server

import kometa.bsp.BspClient
import kometa.bsp.ConnectionFailed
import kometa.bsp.Platform
import kometa.bsp.UnsupportedBuildTarget
import kyo.*
import kyo.McpHandler.ToolOutcome

/** Shared by the tools that talk to a workspace's sbt. */
private[server] object BspTool:
  type Failure = ConnectionFailed | JsonRpcError | Closed | UnsupportedBuildTarget

  /** Runs `use` on the workspace's client, connecting first; failures become tool errors. */
  def run(workspace: Workspace)(use: BspClient => ToolOutcome < (Async & Abort[Failure]))(using
      Frame
  ): ToolOutcome < Async =
    Abort.recover[Failure](failure => ToolOutcome.error(message(failure)))(workspace.bsp.client.map(use))

  def platformName(platform: Platform): String =
    platform match
      case Platform.Jvm    => "JVM"
      case Platform.Js     => "JS"
      case Platform.Native => "Native"

  private def message(failure: Failure): String =
    failure match
      case ConnectionFailed(message)          => message
      case error: JsonRpcError                => error.message
      case _: Closed                          => "sbt closed the connection."
      case UnsupportedBuildTarget(id, reason) => s"Unsupported build target ${id.uri}: $reason"
end BspTool
