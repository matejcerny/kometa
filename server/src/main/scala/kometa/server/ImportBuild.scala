package kometa.server

import kyo.*
import kyo.McpHandler.ToolAnnotations
import kyo.McpHandler.ToolOutcome
import kyo.schema.doc

private[server] object ImportBuild:
  final case class Input(@doc("Name or path of the workspace.") workspace: String) derives Schema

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
end ImportBuild
