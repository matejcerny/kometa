package kometa.server

import kometa.Module
import kyo.*
import kyo.McpHandler.ToolAnnotations
import kyo.McpHandler.ToolOutcome
import kyo.schema.doc

private[server] object ListModules:
  final case class Input(@doc("Name or path of the workspace.") workspace: String) derives Schema

  def handler(workspaces: Workspaces)(using Frame): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "list-modules",
      description =
        s"Lists a workspace's modules (build targets) and their platforms. Starts the workspace's sbt when it isn't running.\n${workspaces.listing}",
      annotations = ToolAnnotations(readOnlyHint = Present(true))
    ): input =>
      BuildTool.withBuild(workspaces, input.workspace)((workspace, _) => workspace.listing.modules.map(reply))

  /** One line per module, by name: name, platform, then `sbt build` for the build definition. */
  def reply(modules: Chunk[Module]): ToolOutcome =
    val lines = if modules.isEmpty then Chunk("No modules.") else modules.sortBy(_.name).map(line)
    ToolOutcome.ok(McpContent.Text(lines.mkString("\n")))

  private def line(module: Module): String =
    val platform = BuildTool.platformName(module.platform)
    if module.isSbtBuild then s"${module.name}  $platform  sbt build" else s"${module.name}  $platform"
end ListModules
