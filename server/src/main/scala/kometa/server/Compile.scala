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

/** `compile`. */
private[server] object Compile:
  val DefaultLimit = 10
  val MessageLimit = 2000

  final case class Input(
      @doc("file: the module holding path. module: one module. all: every module but the sbt build.")
      scope: String,
      @doc("For scope file. Absolute, or relative to Kometa's working folder.") path: Maybe[String] = Absent,
      @doc("For scopes module and all. Name or path of the workspace.") workspace: Maybe[String] = Absent,
      @doc(
        "For scope module. Module name, as list-modules shows it. With platform, a name without a platform suffix " +
          "is a base name: core with JS compiles coreJS."
      ) module: Maybe[String] = Absent,
      @doc(
        "For every scope. Only the modules of this platform: JVM, JS or Native. Without it, a file shared across " +
          "platforms compiles its JVM module."
      ) platform: Maybe[String] = Absent,
      @doc("For every scope. Most errors, warnings and infos to show, errors first.") limit: Int = DefaultLimit,
      @doc("For every scope. Show messages in full instead of cut at 2,000 characters.") fullMessages: Boolean = false
  ) derives Schema

  enum Target:
    case File(path: String)
    case Named(workspace: String, module: String)
    case All(workspace: String)

  final case class Request(target: Target, platform: Maybe[Platform])

  private val annotations =
    ToolAnnotations(readOnlyHint = Present(false), destructiveHint = Present(false), idempotentHint = Present(true))

  private val startsSbt = "Starts the workspace's sbt when it isn't running."

  def handler(workspaces: Workspaces)(using Frame): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "compile",
      description = "Compiles the module holding a file, in the innermost workspace holding it (scope file), " +
        "one module (scope module), or every module of a workspace but the sbt build (scope all); " +
        s"platform narrows each. $startsSbt\n${workspaces.listing}",
      annotations = annotations
    ): input =>
      request(input) match
        case Left(problem)                               => ToolOutcome.error(problem)
        case Right(Request(Target.File(path), platform)) =>
          realPath(path).map:
            case Left(problem) => ToolOutcome.error(problem)
            case Right(file)   =>
              workspaces.containing(file) match
                case Present(workspace) =>
                  BspTool.run(workspace)(
                    compileFile(_, _, workspace, file, platform, input.limit, input.fullMessages)
                  )
                case Absent => ToolOutcome.error(s"$file is outside every workspace. ${workspaces.listing}")
        case Right(Request(Target.Named(workspace, module), platform)) =>
          withWorkspace(workspaces, workspace): (client, progress) =>
            client.modules
              .map(named(_, module, platform))
              .map(compileOrFail(client, progress, _, input.limit, input.fullMessages))
        case Right(Request(Target.All(workspace), platform)) =>
          withWorkspace(workspaces, workspace): (client, progress) =>
            client.modules
              .map(ofPlatform(_, platform))
              .map(compileOrFail(client, progress, _, input.limit, input.fullMessages))

  /** The input checked for the fields its scope needs, and only those. */
  def request(input: Input): Either[String, Request] =
    def needs(field: String, value: Maybe[String]): Either[String, String] =
      value.toOption.toRight(s"Scope ${input.scope} needs $field.")
    def takesNo(fields: (String, Maybe[String])*): Either[String, Unit] =
      val extra = fields.collect { case (field, Present(_)) => field }
      Either.cond(extra.isEmpty, (), s"Scope ${input.scope} takes no ${extra.mkString(" or ")}.")
    val target = input.scope match
      case "file" =>
        for
          path <- needs("path", input.path)
          _ <- takesNo("workspace" -> input.workspace, "module" -> input.module)
        yield Target.File(path)
      case "module" =>
        for
          workspace <- needs("workspace", input.workspace)
          module <- needs("module", input.module)
          _ <- takesNo("path" -> input.path)
        yield Target.Named(workspace, module)
      case "all" =>
        for
          workspace <- needs("workspace", input.workspace)
          _ <- takesNo("path" -> input.path, "module" -> input.module)
        yield Target.All(workspace)
      case other => Left(s"Unknown scope: $other. Known: file, module, all.")
    for
      selected <- target
      platform <- parsePlatform(input.platform)
    yield Request(selected, platform)
  end request

  /** The module named `name`. With `platform`, a name without a platform suffix may be that platform's base name. */
  def named(modules: Chunk[Module], name: String, platform: Maybe[Platform]): Either[String, Chunk[Module]] =
    platform match
      case Absent =>
        modules
          .find(_.name == name)
          .map(Chunk(_))
          .toRight(s"Unknown module: $name. Known: ${modules.map(_.name).sorted.mkString(", ")}.")
      case Present(wanted) =>
        val candidates = modules.filter(_.platform == wanted)
        val wantedName = BspTool.platformName(wanted)
        val names = if candidates.isEmpty then "none" else candidates.map(_.name).sorted.mkString(", ")
        val listing = s"$wantedName modules: $names."
        candidates.find(_.name == name) match
          case Some(module) => Right(Chunk(module))
          case None         =>
            Module.platformSuffix(name) match
              case Present(suffix) if suffix != wanted =>
                Left(s"$name names a ${BspTool.platformName(suffix)} module, not $wantedName. $listing")
              case suffix =>
                // A suffixed name is never a base name.
                val matches = if suffix.isEmpty then candidates.filter(_.baseName == name) else Chunk.empty
                val count = if matches.isEmpty then "No" else "Several"
                Either.cond(matches.size == 1, matches, s"$count $wantedName modules for $name. $listing")
  end named

  /** Every module but the sbt build, only those of `platform` when given. */
  def ofPlatform(modules: Chunk[Module], platform: Maybe[Platform]): Either[String, Chunk[Module]] =
    val code = modules.filterNot(_.isSbtBuild)
    platform match
      case Absent         => Either.cond(code.nonEmpty, code, "No modules.")
      case Present(known) =>
        val selected = code.filter(_.platform == known)
        Either.cond(selected.nonEmpty, selected, s"No ${BspTool.platformName(known)} modules.")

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

  private def parsePlatform(name: Maybe[String]): Either[String, Maybe[Platform]] =
    name match
      case Absent        => Right(Absent)
      case Present(name) =>
        Platform.values.find(BspTool.platformName(_).equalsIgnoreCase(name)) match
          case Some(known) => Right(Present(known))
          case None        =>
            Left(s"Unknown platform: $name. Known: ${Platform.values.map(BspTool.platformName).mkString(", ")}.")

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
      platform: Maybe[Platform],
      limit: Int,
      fullMessages: Boolean
  )(using Frame): ToolOutcome < (Async & Abort[BspTool.Failure]) =
    for
      modules <- client.modules.map(all => platform.fold(all)(wanted => all.filter(_.platform == wanted)))
      sources <- client.sources(modules.map(_.id))
      owner = ModuleSources.moduleOf(file, modules, sources).toChunk
      platformName = platform.fold("")(wanted => s"${BspTool.platformName(wanted)} ")
      outcome <- compileOrFail(
        client,
        progress,
        Either.cond(owner.nonEmpty, owner, s"$file is in no ${platformName}module of ${workspace.name}."),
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
