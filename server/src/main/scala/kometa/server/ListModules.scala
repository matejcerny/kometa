package kometa.server

import kometa.bsp.Module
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
      workspaces
        .find(input.workspace)
        .map:
          case Present(workspace) => BspTool.run(workspace)((client, _) => client.modules.map(reply))
          case Absent             => ToolOutcome.error(workspaces.unknown(Chunk(input.workspace)))

  /** One line per module, by name: name, platform, then `sbt build` for the build definition. */
  def reply(modules: Chunk[Module]): ToolOutcome =
    val lines = if modules.isEmpty then Chunk("No modules.") else modules.sortBy(_.name).map(line)
    ToolOutcome.ok(McpContent.Text(lines.mkString("\n")))

  private def line(module: Module): String =
    val platform = BspTool.platformName(module.platform)
    if module.isSbtBuild then s"${module.name}  $platform  sbt build" else s"${module.name}  $platform"
end ListModules
