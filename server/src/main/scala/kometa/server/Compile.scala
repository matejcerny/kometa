package kometa.server

import kometa.CompileStatus
import kometa.Compiled
import kometa.FileDiagnostics
import kometa.Severity
import kometa.bsp.BspClient
import kometa.bsp.BuildTargetId
import kometa.bsp.FileUri
import kometa.bsp.Module
import kometa.server.BspTool.Input
import kometa.server.BspTool.Request
import kometa.server.BspTool.Target
import kyo.*
import kyo.McpHandler.ToolAnnotations
import kyo.McpHandler.ToolOutcome

import java.util.Locale

/** `compile`. */
private[server] object Compile:
  val MessageLimit = 2000

  private[server] val annotations =
    ToolAnnotations(readOnlyHint = Present(false), destructiveHint = Present(false), idempotentHint = Present(true))

  private[server] val startsSbt = "Starts the workspace's sbt when it isn't running."

  def handler(workspaces: Workspaces)(using Frame): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "compile",
      description = "Compiles the module holding a file, in the innermost workspace holding it (scope file), " +
        "one module (scope module), or every module of a workspace but the sbt build (scope all); " +
        s"platform narrows each. $startsSbt\n${workspaces.listing}",
      annotations = annotations
    ): input =>
      BspTool.request(input) match
        case Left(problem)                               => ToolOutcome.error(problem)
        case Right(Request(Target.File(path), platform)) =>
          BspTool.withFile(workspaces, path): (workspace, file, client, progress) =>
            BspTool
              .moduleOf(client, workspace, file, platform)
              .map(owner => compileOrFail(client, progress, owner.map(Chunk(_)), input.limit, input.fullMessages))
        case Right(Request(Target.Named(workspace, module), platform)) =>
          BspTool.withBuild(workspaces, workspace): (build, progress) =>
            build.modules
              .map(BspTool.named(_, module, platform))
              .map:
                case Right(selected) =>
                  build.compile(selected.map(_.id), progress.update(_)).map(reply(_, _, input.limit, input.fullMessages))
                case Left(problem) => ToolOutcome.error(problem)
        case Right(Request(Target.All(workspace), platform)) =>
          BspTool.withWorkspace(workspaces, workspace): (client, progress) =>
            client.modules
              .map(BspTool.ofPlatform(_, platform))
              .map(compileOrFail(client, progress, _, input.limit, input.fullMessages))

  /** A summary line, sbt's message when it failed the request, then at most `limit` errors sbt logged and stored
    * errors, warnings and infos.
    */
  def reply(
      compiled: Compiled,
      diagnostics: Chunk[FileDiagnostics],
      limit: Int,
      fullMessages: Boolean
  ): ToolOutcome =
    def line(place: String, severity: Severity, message: String): (Severity, String) =
      severity -> s"$place${label(severity)}: ${if fullMessages then message else cut(message)}"
    val located =
      for
        file <- diagnostics
        location = FileUri.toPath(file.fileUri).fold(file.fileUri)(_.toString)
        diagnostic <- file.diagnostics
      yield (location, diagnostic)
    val placed = located
      .filter((_, diagnostic) => diagnostic.severity != Severity.Hint)
      .sortBy((location, diagnostic) =>
        (diagnostic.severity.ordinal, location, diagnostic.start.line, diagnostic.start.character)
      )
      .map: (location, diagnostic) =>
        val place = s"$location:${diagnostic.start.line + 1}:${diagnostic.start.character + 1}: "
        line(place, diagnostic.severity, diagnostic.message)
    val listed = compiled.loggedErrors.map(line(place = "", Severity.Error, _)) ++ placed
    val shown = listed.take(limit)
    def counts(of: Chunk[(Severity, String)]): Chunk[(Severity, Int)] =
      Chunk(Severity.Error, Severity.Warning, Severity.Information)
        .map(severity => severity -> of.count((listedSeverity, _) => listedSeverity == severity))
    val outcome = compiled.status match
      case CompileStatus.Ok                              => "Compiled"
      case CompileStatus.Cancelled                       => "Compilation cancelled"
      case CompileStatus.Error | CompileStatus.Failed(_) => "Compilation failed"
    val totals = counts(listed).collect:
      case (severity, number) if number > 0 || severity != Severity.Information => counted(number, noun(severity))
    val shownTotals = counts(shown).collect { case (severity, number) if number > 0 => counted(number, noun(severity)) }
    val showing =
      if shown.size == listed.size then ""
      else s" (showing ${if shownTotals.isEmpty then "none" else shownTotals.mkString(", ")})"
    val summary = s"$outcome: ${totals.mkString(", ")}$showing"
    val sbtMessage = compiled.status match
      case CompileStatus.Failed(message) => Chunk(message)
      case _                             => Chunk.empty
    ToolOutcome.ok(McpContent.Text((summary +: (sbtMessage ++ shown.map((_, text) => text))).mkString("\n")))
  end reply

  /** Compiles `targets`, passing sbt's progress to `onProgress`, then reads every stored diagnostic. */
  private[server] def compile(client: BspClient, onProgress: String => Unit < Sync, targets: Chunk[BuildTargetId])(
      using Frame
  ): (Compiled, Chunk[FileDiagnostics]) < (Async & Abort[JsonRpcError | Closed]) =
    for
      _ <- onProgress(s"Compiling ${counted(targets.size, "module")}")
      compiled <- client.compile(
        targets,
        onProgress = event =>
          event.message match
            case Present(message) => onProgress(message)
            case Absent           => Kyo.unit
      )
      diagnostics <- client.diagnostics
    yield (compiled, diagnostics)

  private[server] def cut(message: String): String =
    if message.length <= MessageLimit then message
    else s"${message.take(MessageLimit)}… (${grouped(message.length - MessageLimit)} more characters)"

  private[server] def counted(number: Int, noun: String): String =
    s"${grouped(number)} $noun${if number == 1 then "" else "s"}"

  private def compileOrFail(
      client: BspClient,
      progress: Progress,
      modules: Either[String, Chunk[Module]],
      limit: Int,
      fullMessages: Boolean
  )(using Frame): ToolOutcome < (Async & Abort[JsonRpcError | Closed]) =
    modules match
      case Right(selected) =>
        compile(client, progress.update(_), selected.map(_.id)).map(reply(_, _, limit, fullMessages))
      case Left(problem) => ToolOutcome.error(problem)

  private def label(severity: Severity): String = severity match
    case Severity.Error       => "error"
    case Severity.Warning     => "warning"
    case Severity.Information => "info"
    case Severity.Hint        => "hint"

  private def noun(severity: Severity): String =
    if severity == Severity.Information then "info message" else label(severity)

  private def grouped(number: Int): String = "%,d".formatLocal(Locale.ROOT, number)
end Compile
