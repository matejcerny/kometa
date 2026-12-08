package kometa.server

import kometa.server.domain.ImportBuildInput as Input
import kyo.*
import kyo.McpHandler.{ ToolAnnotations, ToolOutcome }

private[server] object ImportBuild:

  def handler(workspaces: Workspaces)(using Frame): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "import-build",
      description =
        s"Reloads a workspace's sbt build, e.g. after a change to build.sbt or project/. Starts the workspace's sbt when it isn't running.\n${workspaces.listing}",
      annotations =
        ToolAnnotations(readOnlyHint = Present(false), destructiveHint = Present(false), idempotentHint = Present(true))
    ): input =>
      BuildTool.withBuild(workspaces, input.workspace): (workspace, _) =>
        workspace.reloading.reload.andThen(
          ToolOutcome.ok(McpContent.Text(s"Loaded the sbt build of ${workspace.name}."))
        )
