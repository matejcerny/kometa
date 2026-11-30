package kometa.server

import kometa.bsp.BspClient
import kometa.bsp.CompileStatus
import kometa.bsp.Diagnostic
import kometa.bsp.FileDiagnostics
import kometa.bsp.FileUri
import kometa.bsp.Module
import kometa.bsp.ModuleSources
import kometa.bsp.Platform
import kometa.bsp.Severity
import kyo.*
import kyo.McpHandler.ToolAnnotations
import kyo.McpHandler.ToolOutcome
import kyo.schema.doc

import java.util.Locale

/** `compile-file`, `compile-module` and `compile-full`. */
private[server] object Compile:
  val DefaultLimit = 10
  val MessageLimit = 2000

  final case class FileInput(
      @doc("Absolute, or relative to Kometa's working folder.") path: String,
      @doc("Most errors and warnings to show, errors first.") limit: Int = DefaultLimit,
      @doc("Show messages in full instead of cut at 2,000 characters.") fullMessages: Boolean = false
  ) derives Schema

  final case class ModuleInput(
      @doc("Name or path of the workspace.") workspace: String,
      @doc("Module name, as list-modules shows it.") module: String,
      @doc("Most errors and warnings to show, errors first.") limit: Int = DefaultLimit,
      @doc("Show messages in full instead of cut at 2,000 characters.") fullMessages: Boolean = false
  ) derives Schema

  final case class FullInput(
      @doc("Name or path of the workspace.") workspace: String,
      @doc("Only the modules of this platform: JVM, JS or Native.") platform: Maybe[String] = Absent,
      @doc("Most errors and warnings to show, errors first.") limit: Int = DefaultLimit,
      @doc("Show messages in full instead of cut at 2,000 characters.") fullMessages: Boolean = false
  ) derives Schema

  private val annotations =
    ToolAnnotations(readOnlyHint = Present(false), destructiveHint = Present(false), idempotentHint = Present(true))

  private val startsSbt = "Starts the workspace's sbt when it isn't running."

  def fileHandler(workspaces: Workspaces)(using Frame): McpHandler[FileInput, ToolOutcome, Nothing] =
    McpHandler.toolRaw[FileInput](
      name = "compile-file",
      description =
        s"Compiles the module a file belongs to, in the innermost workspace holding the file. $startsSbt\n${workspaces.listing}",
      annotations = annotations
    ): input =>
      realPath(input.path).map:
        case Left(problem) => ToolOutcome.error(problem)
        case Right(file)   =>
          workspaces.containing(file) match
            case Present(workspace) =>
              BspTool.run(workspace)(compileFile(_, _, workspace, file, input.limit, input.fullMessages))
            case Absent => ToolOutcome.error(s"$file is outside every workspace. ${workspaces.listing}")

  def moduleHandler(workspaces: Workspaces)(using Frame): McpHandler[ModuleInput, ToolOutcome, Nothing] =
    McpHandler.toolRaw[ModuleInput](
      name = "compile-module",
      description = s"Compiles one module of a workspace. $startsSbt\n${workspaces.listing}",
      annotations = annotations
    ): input =>
      withWorkspace(workspaces, input.workspace): (client, progress) =>
        client.modules
          .map(named(_, input.module))
          .map(compileOrFail(client, progress, _, input.limit, input.fullMessages))

  def fullHandler(workspaces: Workspaces)(using Frame): McpHandler[FullInput, ToolOutcome, Nothing] =
    McpHandler.toolRaw[FullInput](
      name = "compile-full",
      description =
        s"Compiles every module of a workspace, or those of one platform; not the sbt build. $startsSbt\n${workspaces.listing}",
      annotations = annotations
    ): input =>
      withWorkspace(workspaces, input.workspace): (client, progress) =>
        client.modules
          .map(ofPlatform(_, input.platform))
          .map(compileOrFail(client, progress, _, input.limit, input.fullMessages))

  /** The module named `name`, or the error listing the known names. */
  def named(modules: Chunk[Module], name: String): Either[String, Chunk[Module]] =
    modules
      .find(_.name == name)
      .map(Chunk(_))
      .toRight(s"Unknown module: $name. Known: ${modules.map(_.name).sorted.mkString(", ")}.")

  /** Every module but the sbt build, only those of `platform` when given. */
  def ofPlatform(modules: Chunk[Module], platform: Maybe[String]): Either[String, Chunk[Module]] =
    val code = modules.filterNot(_.isSbtBuild)
    platform match
      case Absent        => Either.cond(code.nonEmpty, code, "No modules.")
      case Present(name) =>
        Platform.values.find(BspTool.platformName(_).equalsIgnoreCase(name)) match
          case Some(known) =>
            val selected = code.filter(_.platform == known)
            Either.cond(selected.nonEmpty, selected, s"No ${BspTool.platformName(known)} modules.")
          case None =>
            Left(s"Unknown platform: $name. Known: ${Platform.values.map(BspTool.platformName).mkString(", ")}.")

  /** A summary line, sbt's message when it failed the request, then at most `limit` stored errors and warnings. */
  def reply(
      status: CompileStatus,
      diagnostics: Chunk[FileDiagnostics],
      limit: Int,
      fullMessages: Boolean
  ): ToolOutcome =
    val located =
      for
        file <- diagnostics
        location = FileUri.toPath(file.fileUri).fold(file.fileUri)(_.toString)
        diagnostic <- file.diagnostics
      yield (location, diagnostic)
    def ofSeverity(severity: Severity): Chunk[(String, Diagnostic)] =
      located
        .filter((_, diagnostic) => diagnostic.severity == severity)
        .sortBy((location, diagnostic) => (location, diagnostic.start.line, diagnostic.start.character))
    val errors = ofSeverity(Severity.Error)
    val warnings = ofSeverity(Severity.Warning)
    val shownErrors = errors.take(limit)
    val shownWarnings = warnings.take(limit - shownErrors.size)
    val outcome = status match
      case CompileStatus.Ok                              => "Compiled"
      case CompileStatus.Cancelled                       => "Compilation cancelled"
      case CompileStatus.Error | CompileStatus.Failed(_) => "Compilation failed"
    val shown = Chunk(shownErrors.size -> "error", shownWarnings.size -> "warning")
      .collect { case (number, noun) if number > 0 => counted(number, noun) }
    val showing =
      if shownErrors.size + shownWarnings.size == errors.size + warnings.size then ""
      else s" (showing ${if shown.isEmpty then "none" else shown.mkString(", ")})"
    val summary =
      s"$outcome: ${counted(errors.size, "error")}, ${counted(warnings.size, "warning")}$showing"
    val sbtMessage = status match
      case CompileStatus.Failed(message) => Chunk(message)
      case _                             => Chunk.empty
    val diagnosticLines =
      (shownErrors.map(_ -> "error") ++ shownWarnings.map(_ -> "warning")).map:
        case ((location, diagnostic), severity) =>
          val message = if fullMessages then diagnostic.message else cut(diagnostic.message)
          s"$location:${diagnostic.start.line + 1}:${diagnostic.start.character + 1}: $severity: $message"
    ToolOutcome.ok(McpContent.Text((summary +: (sbtMessage ++ diagnosticLines)).mkString("\n")))
  end reply

  private def realPath(path: String)(using Frame): Either[String, Path] < Async =
    Abort.recover[FileSystemException](error =>
      error match
        case _: FileNotFoundException => Left(s"$path: no such file")
        case _                        => Left(s"$path: ${error.getMessage}")
    )(Path.runReadOnly(Path(path).realPath).map(Right(_)))

  private def withWorkspace(workspaces: Workspaces, nameOrPath: String)(
      use: (BspClient, Progress) => ToolOutcome < (Async & Abort[BspTool.Failure])
  )(using Frame): ToolOutcome < Async =
    workspaces.find(nameOrPath) match
      case Present(workspace) => BspTool.run(workspace)(use)
      case Absent             => ToolOutcome.error(workspaces.unknown(Chunk(nameOrPath)))

  private def compileFile(
      client: BspClient,
      progress: Progress,
      workspace: Workspace,
      file: Path,
      limit: Int,
      fullMessages: Boolean
  )(using Frame): ToolOutcome < (Async & Abort[BspTool.Failure]) =
    for
      modules <- client.modules
      sources <- client.sources(modules.map(_.id))
      owner = ModuleSources.moduleOf(file, modules, sources).toChunk
      outcome <- compileOrFail(
        client,
        progress,
        Either.cond(owner.nonEmpty, owner, s"$file is in no module of ${workspace.name}."),
        limit,
        fullMessages
      )
    yield outcome

  private def compileOrFail(
      client: BspClient,
      progress: Progress,
      modules: Either[String, Chunk[Module]],
      limit: Int,
      fullMessages: Boolean
  )(using Frame): ToolOutcome < (Async & Abort[JsonRpcError | Closed]) =
    modules match
      case Right(selected) =>
        for
          _ <- progress.update(s"Compiling ${counted(selected.size, "module")}")
          status <- client.compile(
            selected.map(_.id),
            onProgress = event =>
              event.message match
                case Present(message) => progress.update(message)
                case Absent           => Kyo.unit
          )
          diagnostics <- client.diagnostics
        yield reply(status, diagnostics, limit, fullMessages)
      case Left(problem) => ToolOutcome.error(problem)

  private def cut(message: String): String =
    if message.length <= MessageLimit then message
    else s"${message.take(MessageLimit)}… (${grouped(message.length - MessageLimit)} more characters)"

  private def counted(number: Int, noun: String): String =
    s"${grouped(number)} $noun${if number == 1 then "" else "s"}"

  private def grouped(number: Int): String = "%,d".formatLocal(Locale.ROOT, number)
end Compile
