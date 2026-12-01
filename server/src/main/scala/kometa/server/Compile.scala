package kometa.server

import kometa.bsp.BspClient
import kometa.bsp.CompileStatus
import kometa.bsp.Compiled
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
      @doc("Most errors, warnings and infos to show, errors first.") limit: Int = DefaultLimit,
      @doc("Show messages in full instead of cut at 2,000 characters.") fullMessages: Boolean = false
  ) derives Schema

  final case class ModuleInput(
      @doc("Name or path of the workspace.") workspace: String,
      @doc("Module name, as list-modules shows it.") module: String,
      @doc("Most errors, warnings and infos to show, errors first.") limit: Int = DefaultLimit,
      @doc("Show messages in full instead of cut at 2,000 characters.") fullMessages: Boolean = false
  ) derives Schema

  final case class FullInput(
      @doc("Name or path of the workspace.") workspace: String,
      @doc("Only the modules of this platform: JVM, JS or Native.") platform: Maybe[String] = Absent,
      @doc("Most errors, warnings and infos to show, errors first.") limit: Int = DefaultLimit,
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

  private def realPath(path: String)(using Frame): Either[String, Path] < Async =
    Abort.recover[FileSystemException](error =>
      error match
        case _: FileNotFoundException => Left(s"$path: no such file")
        case _                        => Left(s"$path: ${error.getMessage}")
    )(RealPath.of(Path(path)).map(Right(_)))

  private def withWorkspace(workspaces: Workspaces, nameOrPath: String)(
      use: (BspClient, Progress) => ToolOutcome < (Async & Abort[BspTool.Failure])
  )(using Frame): ToolOutcome < Async =
    workspaces
      .find(nameOrPath)
      .map:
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
          compiled <- client.compile(
            selected.map(_.id),
            onProgress = event =>
              event.message match
                case Present(message) => progress.update(message)
                case Absent           => Kyo.unit
          )
          diagnostics <- client.diagnostics
        yield reply(compiled, diagnostics, limit, fullMessages)
      case Left(problem) => ToolOutcome.error(problem)

  private def label(severity: Severity): String = severity match
    case Severity.Error       => "error"
    case Severity.Warning     => "warning"
    case Severity.Information => "info"
    case Severity.Hint        => "hint"

  private def noun(severity: Severity): String =
    if severity == Severity.Information then "info message" else label(severity)

  private def cut(message: String): String =
    if message.length <= MessageLimit then message
    else s"${message.take(MessageLimit)}… (${grouped(message.length - MessageLimit)} more characters)"

  private def counted(number: Int, noun: String): String =
    s"${grouped(number)} $noun${if number == 1 then "" else "s"}"

  private def grouped(number: Int): String = "%,d".formatLocal(Locale.ROOT, number)
end Compile
