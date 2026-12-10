package kometa.server

import kometa.domain.{ CommandStatus, FileDiagnostics, Ran }
import kometa.server.domain.RunCommandInput as Input
import kyo.*
import kyo.McpHandler.{ ToolAnnotations, ToolOutcome }

/** `run-command`. */
private[server] object RunCommand:

  def handler(workspaces: Workspaces)(using Frame): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "run-command",
      description = "Runs an sbt command line in a workspace, as typed at sbt's prompt, and shows whether it " +
        "worked, the errors sbt logged and the compile diagnostics. Use compile and test to compile and test. " +
        "Refuses exit, shutdown, reboot, set, session, reload and watch mode (~). A command reading keyboard " +
        s"input waits until the call is cancelled. ${Compile.startsSbt}\n${workspaces.listing}",
      annotations =
        ToolAnnotations(readOnlyHint = Present(false), destructiveHint = Present(true), idempotentHint = Present(false))
    ): input =>
      refusal(input.command) match
        case Present(problem) => ToolOutcome.error(problem)
        case Absent           =>
          BuildTool.withBuild(workspaces, input.workspace): (workspace, progress) =>
            progress
              .update(s"Running ${input.command}")
              .andThen(workspace.commandRunning.runCommand(input.command, progress.update(_)))
              .map(reply(_, _, input.limit, input.fullMessages))

  /** Why Kometa won't run `commandLine`, checking every command in it. */
  def refusal(commandLine: String): Maybe[String] =
    val commands = Chunk.from(commandLine.split(';')).map(_.trim).filter(_.nonEmpty)
    if commands.isEmpty then Present("No command given.")
    else Maybe.fromOption(commands.map(refusalOf).collectFirst { case Present(problem) => problem })

  /** The outcome with the counts, sbt's message when it failed the command, then at most `limit` errors sbt logged and
    * stored errors, warnings and infos.
    */
  def reply(ran: Ran, diagnostics: Chunk[FileDiagnostics], limit: Int, fullMessages: Boolean): ToolOutcome =
    val (outcome, sbtMessage) = ran.status match
      case CommandStatus.Finished        => ("Command finished", Absent)
      case CommandStatus.Failed(message) => ("Command failed", Present(message))
      case CommandStatus.Rejected => ("Command rejected", Present("sbt rejected it, as it does an unknown command."))
    ToolOutcome.ok(
      McpContent.Text(Compile.listing(outcome, sbtMessage, ran.loggedErrors, diagnostics, limit, fullMessages))
    )

  private def refusalOf(command: String): Maybe[String] =
    command.takeWhile(!_.isWhitespace) match
      case name if name.startsWith("~")            => Present(s"$command: watch mode never finishes.")
      case name @ ("exit" | "shutdown" | "reboot") => Present(s"$name would stop the workspace's sbt.")
      case name @ ("set" | "session") => Present(s"$name would change the sbt session, which the user shares.")
      case "reload"                   => Present("reload: use import-build instead.")
      case _                          => Absent
end RunCommand
