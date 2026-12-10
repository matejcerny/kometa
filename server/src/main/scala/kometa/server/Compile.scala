package kometa.server

import java.util.Locale
import kometa.Compilation
import kometa.domain.{ BuildFailure, CompileStatus, Compiled, FileDiagnostics, FileUri, Module, Severity }
import kometa.server.domain.{ BuildToolInput as Input, Request, Target }
import kyo.*
import kyo.McpHandler.{ ToolAnnotations, ToolOutcome }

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
      BuildTool.request(input) match
        case Left(problem)                               => ToolOutcome.error(problem)
        case Right(Request(Target.File(path), platform)) =>
          BuildTool.withBuildOf(workspaces, path): (workspace, file, progress) =>
            val compilation = workspace.compilation
            compilation
              .moduleOf(file, platform)
              .map: owner =>
                val selected = owner.map(Chunk(_)).toOption.toRight(BuildTool.noModule(workspace, file, platform))
                compileOrFail(compilation, progress, selected, input)
        case Right(Request(Target.Named(name, module), platform)) =>
          BuildTool.withBuild(workspaces, name.value): (workspace, progress) =>
            val compilation = workspace.compilation
            compilation.modules.map(all =>
              compileOrFail(compilation, progress, BuildTool.named(all, module, platform), input)
            )
        case Right(Request(Target.All(name), platform)) =>
          BuildTool.withBuild(workspaces, name.value): (workspace, progress) =>
            val compilation = workspace.compilation
            compilation.modules.map(all =>
              compileOrFail(compilation, progress, BuildTool.ofPlatform(all, platform), input)
            )

  /** A summary line, sbt's message when it failed the request, then at most `limit` errors sbt logged and stored
    * errors, warnings and infos.
    */
  def reply(
      compiled: Compiled,
      diagnostics: Chunk[FileDiagnostics],
      limit: Int,
      fullMessages: Boolean
  ): ToolOutcome =
    val outcome = compiled.status match
      case CompileStatus.Ok                              => "Compiled"
      case CompileStatus.Cancelled                       => "Compilation cancelled"
      case CompileStatus.Error | CompileStatus.Failed(_) => "Compilation failed"
    val sbtMessage = compiled.status match
      case CompileStatus.Failed(message) => Present(message)
      case _                             => Absent
    ToolOutcome.ok(
      McpContent.Text(listing(outcome, sbtMessage, compiled.loggedErrors, diagnostics, limit, fullMessages))
    )
  end reply

  /** `outcome` with the counts, `sbtMessage`, then at most `limit` of `loggedErrors` and the stored errors, warnings
    * and infos.
    */
  def listing(
      outcome: String,
      sbtMessage: Maybe[String],
      loggedErrors: Chunk[String],
      diagnostics: Chunk[FileDiagnostics],
      limit: Int,
      fullMessages: Boolean
  ): String =
    def line(place: String, severity: Severity, message: String): (Severity, String) =
      severity -> s"$place${label(severity)}: ${if fullMessages then message else cut(message)}"
    // A source in several modules has each module's copy of a diagnostic.
    val located =
      val all =
        for
          file <- diagnostics
          location = FileUri.toPath(file.fileUri).fold(file.fileUri.value)(_.toString)
          diagnostic <- file.diagnostics
        yield (location, diagnostic)
      all.distinct
    val placed = located
      .filter((_, diagnostic) => diagnostic.severity != Severity.Hint)
      .sortBy((location, diagnostic) =>
        (diagnostic.severity.ordinal, location, diagnostic.start.line.value, diagnostic.start.character.value)
      )
      .map: (location, diagnostic) =>
        val place = s"$location:${diagnostic.start.line.oneBased}:${diagnostic.start.character.oneBased}: "
        line(place, diagnostic.severity, diagnostic.message)
    val listed = loggedErrors.map(line(place = "", Severity.Error, _)) ++ placed
    val shown = listed.take(limit)
    def counts(of: Chunk[(Severity, String)]): Chunk[(Severity, Int)] =
      Chunk(Severity.Error, Severity.Warning, Severity.Information)
        .map(severity => severity -> of.count((listedSeverity, _) => listedSeverity == severity))
    val totals = counts(listed).collect:
      case (severity, number) if number > 0 || severity != Severity.Information => counted(number, noun(severity))
    val shownTotals = counts(shown).collect { case (severity, number) if number > 0 => counted(number, noun(severity)) }
    val showing =
      if shown.size == listed.size then ""
      else s" (showing ${if shownTotals.isEmpty then "none" else shownTotals.mkString(", ")})"
    val summary = s"$outcome: ${totals.mkString(", ")}$showing"
    (summary +: (Chunk.from(sbtMessage.toOption) ++ shown.map((_, text) => text))).mkString("\n")
  end listing

  private[server] def cut(message: String): String =
    if message.length <= MessageLimit then message
    else s"${message.take(MessageLimit)}… (${grouped(message.length - MessageLimit)} more characters)"

  private[server] def counted(number: Int, noun: String): String =
    s"${grouped(number)} $noun${if number == 1 then "" else "s"}"

  private def compileOrFail(
      compilation: Compilation,
      progress: Progress,
      modules: Either[String, Chunk[Module]],
      input: Input
  )(using Frame): ToolOutcome < (Async & Abort[BuildFailure]) =
    // sbt's BSP compile command skips the build definition.
    val compilable = modules.flatMap: selected =>
      selected
        .find(_.isSbtBuild)
        .map(build => s"${build.name} is the sbt build; import-build compiles it.")
        .toLeft(selected)
    compilable match
      case Right(selected) =>
        progress
          .update(s"Compiling ${counted(selected.size, "module")}")
          .andThen(compilation.compile(selected.map(_.id), progress.update(_)))
          .map(reply(_, _, input.limit, input.fullMessages))
      case Left(problem) => ToolOutcome.error(problem)
  end compileOrFail

  private def label(severity: Severity): String = severity match
    case Severity.Error       => "error"
    case Severity.Warning     => "warning"
    case Severity.Information => "info"
    case Severity.Hint        => "hint"

  private def noun(severity: Severity): String =
    if severity == Severity.Information then "info message" else label(severity)

  private def grouped(number: Int): String = "%,d".formatLocal(Locale.ROOT, number)
end Compile
