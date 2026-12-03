package kometa.server

import kometa.Build
import kometa.BuildFailure
import kometa.Named
import kometa.Platform
import kometa.bsp.BspClient
import kometa.bsp.ConnectionFailed
import kometa.bsp.Module
import kometa.bsp.ModuleSources
import kometa.bsp.UnsupportedBuildTarget
import kyo.*
import kyo.McpHandler.ToolOutcome
import kyo.schema.doc

/** Shared by the tools that talk to a workspace's sbt. */
private[server] object BspTool:
  type Failure = ConnectionFailed | JsonRpcError | Closed | UnsupportedBuildTarget

  val DefaultLimit = 10

  final case class Input(
      @doc("file: the module holding path. module: one module. all: every module of a workspace.")
      scope: String,
      @doc("For scope file. Absolute, or relative to Kometa's working folder.") path: Maybe[String] = Absent,
      @doc("For scopes module and all. Name or path of the workspace.") workspace: Maybe[String] = Absent,
      @doc(
        "For scope module. Module name, as list-modules shows it. With platform, a name without a platform suffix " +
          "is a base name: core with JS is coreJS."
      ) module: Maybe[String] = Absent,
      @doc(
        "For every scope. Only the modules of this platform: JVM, JS or Native. Without it, a file shared across " +
          "platforms uses its JVM module."
      ) platform: Maybe[String] = Absent,
      @doc("For every scope. Most messages to show, errors first.") limit: Int = DefaultLimit,
      @doc("For every scope. Show messages in full instead of cut at 2,000 characters.") fullMessages: Boolean = false
  ) derives Schema

  enum Target:
    case File(path: String)
    case Named(workspace: String, module: String)
    case All(workspace: String)

  final case class Request(target: Target, platform: Maybe[Platform])

  /** Runs `use` on the workspace's client, connecting first, reporting progress; failures become tool errors. */
  def run(workspace: Workspace)(use: (BspClient, Progress) => ToolOutcome < (Async & Abort[Failure]))(using
      Frame
  ): ToolOutcome < Async =
    loading(workspace)(progress => workspace.bsp.client.map(use(_, progress)))

  /** Runs `use`, reporting the build loading until `use` updates the progress; failures become tool errors. */
  def loading(workspace: Workspace)(use: Progress => ToolOutcome < (Async & Abort[Failure]))(using
      Frame
  ): ToolOutcome < Async =
    Abort.recover[Failure](failure => ToolOutcome.error(message(failure)))(
      Progress.run(s"Loading the sbt build of ${workspace.name}")(use)
    )

  /** Like `run`, for the workspace named or at `nameOrPath`. */
  def withWorkspace(workspaces: Workspaces, nameOrPath: String)(
      use: (BspClient, Progress) => ToolOutcome < (Async & Abort[Failure])
  )(using Frame): ToolOutcome < Async =
    workspaces
      .find(nameOrPath)
      .map:
        case Present(workspace) => run(workspace)(use)
        case Absent             => ToolOutcome.error(workspaces.unknown(Chunk(nameOrPath)))

  /** Runs `use` on the build of the workspace named or at `nameOrPath`, reporting progress; failures become tool
    * errors.
    */
  def withBuild(workspaces: Workspaces, nameOrPath: String)(
      use: (Build, Progress) => ToolOutcome < (Async & Abort[BuildFailure])
  )(using Frame): ToolOutcome < Async =
    workspaces
      .find(nameOrPath)
      .map:
        case Present(workspace) =>
          Abort.recover[BuildFailure](failure => ToolOutcome.error(failure.message))(
            Progress.run(s"Loading the sbt build of ${workspace.name}")(use(workspace.build, _))
          )
        case Absent => ToolOutcome.error(workspaces.unknown(Chunk(nameOrPath)))

  /** Like `run`, in the innermost workspace holding the file at `path`, given its real path. */
  def withFile(workspaces: Workspaces, path: String)(
      use: (Workspace, Path, BspClient, Progress) => ToolOutcome < (Async & Abort[Failure])
  )(using Frame): ToolOutcome < Async =
    realPath(path).map:
      case Left(problem) => ToolOutcome.error(problem)
      case Right(file)   =>
        workspaces.containing(file) match
          case Present(workspace) => run(workspace)(use(workspace, file, _, _))
          case Absent             => ToolOutcome.error(s"$file is outside every workspace. ${workspaces.listing}")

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
  def named[M <: Named](modules: Chunk[M], name: String, platform: Maybe[Platform]): Either[String, Chunk[M]] =
    platform match
      case Absent =>
        modules
          .find(_.name == name)
          .map(Chunk(_))
          .toRight(s"Unknown module: $name. Known: ${modules.map(_.name).sorted.mkString(", ")}.")
      case Present(wanted) =>
        val candidates = modules.filter(_.platform == wanted)
        val wantedName = platformName(wanted)
        val names = if candidates.isEmpty then "none" else candidates.map(_.name).sorted.mkString(", ")
        val listing = s"$wantedName modules: $names."
        candidates.find(_.name == name) match
          case Some(module) => Right(Chunk(module))
          case None         =>
            Platform.fromSuffix(name) match
              case Present(suffix) if suffix != wanted =>
                Left(s"$name names a ${platformName(suffix)} module, not $wantedName. $listing")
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
        Either.cond(selected.nonEmpty, selected, s"No ${platformName(known)} modules.")

  /** The module holding `file`, only among those of `platform` when given. */
  def moduleOf(client: BspClient, workspace: Workspace, file: Path, platform: Maybe[Platform])(using
      Frame
  ): Either[String, Module] < (Async & Abort[Failure]) =
    for
      modules <- client.modules.map(all => platform.fold(all)(wanted => all.filter(_.platform == wanted)))
      sources <- client.sources(modules.map(_.id))
    yield
      val platformLabel = platform.fold("")(wanted => s"${platformName(wanted)} ")
      ModuleSources
        .moduleOf(file, modules, sources)
        .toOption
        .toRight(s"$file is in no ${platformLabel}module of ${workspace.name}.")

  private def realPath(path: String)(using Frame): Either[String, Path] < Async =
    Abort.recover[FileSystemException](error =>
      error match
        case _: FileNotFoundException => Left(s"$path: no such file")
        case _                        => Left(s"$path: ${error.getMessage}")
    )(RealPath.of(Path(path)).map(Right(_)))

  def platformName(platform: Platform): String =
    platform match
      case Platform.Jvm    => "JVM"
      case Platform.Js     => "JS"
      case Platform.Native => "Native"

  def message(failure: Failure): String =
    failure match
      case ConnectionFailed(message)          => message
      case error: JsonRpcError                => error.message
      case _: Closed                          => "sbt closed the connection."
      case UnsupportedBuildTarget(id, reason) => s"Unsupported build target ${id.uri}: $reason"

  private def parsePlatform(name: Maybe[String]): Either[String, Maybe[Platform]] =
    name match
      case Absent        => Right(Absent)
      case Present(name) =>
        Platform.values.find(platformName(_).equalsIgnoreCase(name)) match
          case Some(known) => Right(Present(known))
          case None        =>
            Left(s"Unknown platform: $name. Known: ${Platform.values.map(platformName).mkString(", ")}.")
end BspTool
