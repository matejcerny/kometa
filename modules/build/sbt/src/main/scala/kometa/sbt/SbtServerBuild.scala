package kometa.sbt

import kometa.domain.{
  BuildFailure,
  CommandStatus,
  CompileStatus,
  Compiled,
  FileDiagnostics,
  FileUri,
  FormatStatus,
  Formatted,
  LogLevel,
  LogLine,
  Module,
  ModuleClasspath,
  ModuleId,
  ModuleTests,
  Platform,
  Ran,
  ScalaSources,
  Severity,
  SourcesJar,
  TestStatus,
  Tested
}
import kometa.sbt.domain.{
  ActiveServer,
  Address,
  BuildTargetId,
  CancelRequestParams,
  CompileResult,
  ExecParams,
  InitializationOptions,
  Initialize,
  LogMessageParams,
  ScalaTestParams,
  Target,
  TaskParams,
  TestClasses,
  TestParams,
  TestResult,
  TokenFile,
  UnsupportedBuildTarget
}
import kometa.{ Classpaths, CommandRunning, DependencySources, Formatting, Reloading, Testing }
import kyo.*
import kyo.net.{ Connection, NetException, NetPlatform }

/** The build as the workspace's sbt answers on its own socket, without BSP. Lists BSP's build targets and their
  * sources; a module's ID is its target URI.
  *
  * When no sbt answers, `start` runs and the call connects once more. `accept` gets each listing's base folders, and
  * fails to refuse that sbt.
  */
final class SbtServerBuild(
    workspace: Path,
    start: Unit < (Async & Abort[BuildFailure]),
    accept: Chunk[Path] => Unit < (Async & Abort[BuildFailure])
) extends Testing
    with Reloading
    with DependencySources
    with Classpaths
    with CommandRunning
    with Formatting:
  import SbtServerBuild.*

  def modules(using Frame): Chunk[Module] < (Async & Abort[BuildFailure]) =
    Scope.run(connect(onReceived = _ => ()).map(session => targets(session.handler))).map(_.map(module))

  def moduleOf(file: Path, platform: Maybe[Platform])(using Frame): Maybe[Module] < (Async & Abort[BuildFailure]) =
    Scope.run:
      for
        session <- connect(onReceived = _ => ())
        all <- targets(session.handler)
        candidates = platform.fold(all)(wanted => all.filter(_.platform == wanted))
        held <- sources(session.handler, candidates)
      yield ModuleSources.moduleOf(file, candidates, held).map(module)

  /** Every module's sources but the sbt build's. */
  def scalaSources(using Frame): Chunk[ScalaSources] < (Async & Abort[BuildFailure]) =
    Scope.run:
      for
        session <- connect(onReceived = _ => ())
        code <- targets(session.handler).map(_.filterNot(_.isSbtBuild))
        held <- sources(session.handler, code)
      yield ModuleSources.scalaSources(code, held)

  /** Every module's sources jars but the sbt build's. sbt downloads missing ones first. */
  def sourcesJars(using Frame): Chunk[SourcesJar] < (Async & Abort[BuildFailure]) =
    Scope.run:
      for
        session <- connect(onReceived = _ => ())
        code <- targets(session.handler).map(_.filterNot(_.isSbtBuild))
        answer <- ask[ExecParams, DependencySourcesAnswer](
          session.handler,
          "sbt/exec",
          ExecParams(code.map(_.id.uri).mkString("bspBuildTargetDependencySources ", " ", "")),
          request = "the dependency sources"
        )
      yield answer.jars

  /** Every module's class folder and classpath but the sbt build's. */
  def classpaths(using Frame): Chunk[ModuleClasspath] < (Async & Abort[BuildFailure]) =
    Scope.run:
      for
        session <- connect(onReceived = _ => ())
        code <- targets(session.handler).map(_.filterNot(_.isSbtBuild))
        answer <- ask[ExecParams, ScalacOptions](
          session.handler,
          "sbt/exec",
          ExecParams(code.map(_.id.uri).mkString("bspBuildTargetScalacOptions ", " ", "")),
          request = "the classpaths"
        )
      yield answer.classpaths(code.map(module))

  /** Runs the command BSP's `workspace/reload` runs, which fails without prompting. With no sbt running, starts one and
    * only lists: a fresh sbt has just loaded the build.
    */
  def reload(using Frame): Unit < (Async & Abort[BuildFailure]) =
    Scope.run:
      DiagnosticsStore.init.map: store =>
        def published(envelope: JsonRpcEnvelope): Unit < Sync =
          if startsCommand(envelope) then store.clear else store.record(envelope)
        Abort.recover[NotRunning](_ =>
          start.andThen(connectStarted(published)).map(session => targets(session.handler)).unit
        )(
          connectRunning(published).map: session =>
            targets(session.handler).andThen(session.untilNextReply).andThen(bspReload(session, store))
        )

  /** Runs the command BSP's `buildTarget/compile` runs, which compiles only the given targets. */
  def compile(modules: Chunk[ModuleId], onProgress: String => Unit < Sync)(using
      Frame
  ): (Compiled, Chunk[FileDiagnostics]) < (Async & Abort[BuildFailure]) =
    val command = modules.map(_.value).mkString("bspBuildTargetCompile ", " ", "")
    def failure(status: CompileStatus): Maybe[String] = status match
      case CompileStatus.Failed(message) => Present(message)
      case _                             => Absent
    collected(onProgress, failure)(session => runCompile(session.handler, command)).map:
      (status, logged, diagnostics) => (Compiled(status, logged), diagnostics)

  /** Lists first, so `accept` can refuse the sbt. */
  def runCommand(commandLine: String, onProgress: String => Unit < Sync)(using
      Frame
  ): (Ran, Chunk[FileDiagnostics]) < (Async & Abort[BuildFailure]) =
    Scope
      .run(connect(onReceived = _ => ()).map(session => listing(session.handler)))
      .andThen(runAccepted(commandLine, onProgress))

  /** Runs a command on an sbt a listing has accepted. */
  private def runAccepted(commandLine: String, onProgress: String => Unit < Sync)(using
      Frame
  ): (Ran, Chunk[FileDiagnostics]) < (Async & Abort[BuildFailure]) =
    def failure(status: CommandStatus): Maybe[String] = status match
      case CommandStatus.Failed(message) => Present(message)
      case _                             => Absent
    collected(onProgress, failure)(execute(_, commandLine)).map: (status, logged, diagnostics) =>
      (Ran(status, logged), diagnostics)

  /** Runs sbt-scalafmt's `scalafmtOnly` on the project holding one of `files`, or on the root project when only the sbt
    * build holds them.
    */
  def format(files: Chunk[Path], onProgress: String => Unit < Sync)(using
      Frame
  ): Formatted < (Async & Abort[BuildFailure]) =
    Scope
      .run:
        for
          session <- connect(onReceived = _ => ())
          listed <- listing(session.handler)
          all <- modulesOf(listed)
          held <- sources(session.handler, all)
        yield formatCommand(files, all, held, listed.rootProject)
      .map(command => Abort.get(command).map(formatted(_, onProgress)))

  /** Runs sbt-scalafmt's `scalafmtAll`, then `scalafmtSbt`, on the root project and those it aggregates. */
  def formatAll(onProgress: String => Unit < Sync)(using Frame): Formatted < (Async & Abort[BuildFailure]) =
    Scope
      .run(connect(onReceived = _ => ()).map(session => listing(session.handler)))
      .map(listed => Abort.get(root(listed.rootProject)))
      .map(project => formatted(s"$project/scalafmtAll; $project/scalafmtSbt", onProgress))

  /** sbt rejects a command naming a key no plugin defines. */
  private def formatted(command: String, onProgress: String => Unit < Sync)(using
      Frame
  ): Formatted < (Async & Abort[BuildFailure]) =
    runAccepted(command, onProgress).map: (ran, _) =>
      val status = ran.status match
        case CommandStatus.Finished        => FormatStatus.Finished
        case CommandStatus.Failed(message) => FormatStatus.Failed(message)
        case CommandStatus.Rejected        => FormatStatus.PluginMissing
      Formatted(status, ran.loggedErrors)

  /** Runs a command on a fresh connection, which gets sbt's stored diagnostics again, with its one-line logged errors
    * but the `failure` message sbt also logs.
    */
  private def collected[A](onProgress: String => Unit < Sync, failure: A => Maybe[String])(
      run: Session => A < (Async & Abort[BuildFailure])
  )(using Frame): (A, Chunk[String], Chunk[FileDiagnostics]) < (Async & Abort[BuildFailure]) =
    Scope.run:
      for
        store <- DiagnosticsStore.init
        loggedErrors <- AtomicRef.init(Chunk.empty[String])
        started <- AtomicBoolean.init
        session <- connect(received(store, loggedErrors, started, onProgress))
        _ <- session.untilNextReply
        status <- run(session)
        logged <- loggedErrors.get
        diagnostics <- store.snapshot
      yield (status, failure(status).fold(logged)(message => logged.filterNot(_ == message)), diagnostics)

  /** Runs the command BSP's `buildTarget/test` runs, so sbt answers with BSP's test result. */
  def test(tests: Chunk[ModuleTests], onLog: LogLine => Unit < Sync)(using
      Frame
  ): Tested < (Async & Abort[BuildFailure]) =
    val items = tests.map(item => TestClasses(BuildTargetId(item.module.value), item.classes))
    val params = TestParams(items.map(_.target), dataKind = "scala-test", ScalaTestParams(items))
    Scope.run:
      for
        log <- AtomicRef.init(Chunk.empty[LogLine])
        session <- connect(logged(log, onLog))
        _ <- session.untilNextReply
        status <- runTests(session.handler, s"bspBuildTargetTest ${Json.encode(params)}")
        lines <- log.get
      yield Tested(status, lines)

  def outputPaths(modules: Chunk[ModuleId])(using Frame): Chunk[Path] < (Async & Abort[BuildFailure]) =
    val command = modules.map(_.value).mkString("bspBuildTargetOutputPaths ", " ", "")
    Scope.run:
      for
        session <- connect(onReceived = _ => ())
        answer <- ask[ExecParams, OutputPaths](
          session.handler,
          "sbt/exec",
          ExecParams(command),
          request = "the output paths"
        )
      yield answer.paths

  private def targets(handler: JsonRpcHandler)(using Frame): Chunk[Target] < (Async & Abort[BuildFailure]) =
    listing(handler).map(modulesOf)

  /** BSP's build targets, once `accept` takes their base folders. */
  private def listing(handler: JsonRpcHandler)(using Frame): BuildTargets < (Async & Abort[BuildFailure]) =
    ask[ExecParams, BuildTargets](
      handler,
      "sbt/exec",
      ExecParams("bspWorkspaceBuildTargets"),
      request = "the build targets"
    ).map(listed => accept(listed.baseFolders).andThen(listed))

  private def modulesOf(listed: BuildTargets)(using Frame): Chunk[Target] < Abort[BuildFailure] =
    Abort.recover[UnsupportedBuildTarget](unsupported => Abort.fail(BuildFailure(unsupported.message)))(
      listed.modules
    )

  /** No sources are asked for no modules. */
  private def sources(handler: JsonRpcHandler, modules: Chunk[Target])(using
      Frame
  ): Chunk[domain.ModuleSources] < (Async & Abort[BuildFailure]) =
    if modules.isEmpty then Kyo.lift(Chunk.empty[domain.ModuleSources])
    else
      val command = modules.map(_.id.uri).mkString("bspBuildTargetSources ", " ", "")
      ask[ExecParams, Sources](handler, "sbt/exec", ExecParams(command), request = "the sources").map(_.items)

  /** sbt answers `bspReload <id>` to the request with that ID, and publishes the errors of a build that fails to load.
    */
  private def bspReload(session: Session, store: DiagnosticsStore)(using Frame): Unit < (Async & Abort[BuildFailure]) =
    def failed(error: JsonRpcError | Closed): Unit < (Sync & Abort[BuildFailure]) =
      error match
        case _: Closed           => Abort.fail(closedConnection)
        case error: JsonRpcError =>
          val reply = error match
            case internal: JsonRpcInternalError => internalErrorMessage(internal)
            case other                          => other.message
          store.snapshot.map(published => Abort.fail(BuildFailure(reloadFailure(reply, published))))
    session.nextId.map: id =>
      Abort.recover[JsonRpcError | Closed](failed)(
        session.handler.call[ExecParams, Structure.Value]("sbt/exec", ExecParams(s"bspReload $id")).unit
      )

  private def module(target: Target): Module =
    Module(ModuleId(target.id.uri), target.name, target.baseName, target.platform, target.isSbtBuild, target.isTest)

  /** `onReceived` sees each envelope sbt sends, in wire order, before the handler does. */
  private def connect(onReceived: JsonRpcEnvelope => Unit < Sync)(using
      Frame
  ): Session < (Async & Scope & Abort[BuildFailure]) =
    Abort.recover[NotRunning](_ => start.andThen(connectStarted(onReceived)))(connectRunning(onReceived))

  /** Connects after the start-up, when no sbt answering fails the call. */
  private def connectStarted(onReceived: JsonRpcEnvelope => Unit < Sync)(using
      Frame
  ): Session < (Async & Scope & Abort[BuildFailure]) =
    Abort.recover[NotRunning](notRunning => Abort.fail(BuildFailure(notRunning.message)))(connectRunning(onReceived))

  private def connectRunning(onReceived: JsonRpcEnvelope => Unit < Sync)(using
      Frame
  ): Session < (Async & Scope & Abort[BuildFailure | NotRunning]) =
    for
      server <- activeServer
      connection <- open(server.address)
      transport <- JsonRpcTransport.fromWire(SocketWire(connection), JsonRpcFramer.contentLength)
      sent <- AtomicLong.init
      listening <- AtomicRef.init[Listening](Listening.Always)
      ids = JsonRpcIdStrategy.Custom(() => sent.incrementAndGet.map(count => JsonRpcId(s"kometa-$count")))
      tapped = Tapped(transport, untilReply(listening, onReceived))
      handler <- JsonRpcHandler.init(tapped, JsonRpcHandler.Config.default.idStrategy(ids))()
      _ <- server.tokenFile match
        case Present(tokenFile) => authenticate(handler, tokenFile, attempt = 1)
        case Absent             => initialize(handler, token = Absent)
    yield Session(handler, sent, listening)

  private def untilReply(listening: AtomicRef[Listening], onReceived: JsonRpcEnvelope => Unit < Sync)(
      envelope: JsonRpcEnvelope
  )(using Frame): Unit < Sync =
    listening.get.map: current =>
      (current, envelope) match
        case (Listening.Replied, _)                                                         => Kyo.unit
        case (Listening.UntilReply(awaited), JsonRpcResponse(id, _, _, _)) if id == awaited =>
          listening.set(Listening.Replied)
        case _ => onReceived(envelope)

  private def initialize(handler: JsonRpcHandler, token: Maybe[String])(using
      Frame
  ): Unit < (Async & Abort[BuildFailure]) =
    val params = Initialize(InitializationOptions(token, skipAnalysis = true))
    ask[Initialize, Structure.Value](handler, "initialize", params, request = "initialize").unit

  /** sbt replaces its token on each use, so a refused one may be spent; sbtn reads it again too. */
  private def authenticate(handler: JsonRpcHandler, tokenFile: Path, attempt: Int)(using
      Frame
  ): Unit < (Async & Abort[BuildFailure]) =
    token(tokenFile).map: current =>
      val initialized = initialize(handler, Present(current))
      if attempt == handshakeAttempts then initialized
      else Abort.recover[BuildFailure](_ => authenticate(handler, tokenFile, attempt + 1))(initialized)

  private def token(tokenFile: Path)(using Frame): String < (Sync & Abort[BuildFailure]) =
    for
      text <- Abort.recover[FileSystemException](error => Abort.fail(BuildFailure(s"$tokenFile: ${error.getMessage}")))(
        Path.runReadOnly(tokenFile.read)
      )
      file <- Abort.get(
        Json.decode[TokenFile](text).mapFailure(error => BuildFailure(s"$tokenFile: ${error.getMessage}"))
      )
    yield file.token

  private def activeServer(using Frame): Server < (Sync & Abort[BuildFailure | NotRunning]) =
    val file = workspace / "project" / "target" / "active.json"
    def unreadable(error: FileSystemException): BuildFailure | NotRunning =
      error match
        case _: FileNotFoundException => NotRunning(s"No sbt server is running in $workspace.")
        case _                        => BuildFailure(s"$file: ${error.getMessage}")
    for
      text <- Abort.recover[FileSystemException](error => Abort.fail(unreadable(error)))(Path.runReadOnly(file.read))
      active <- Abort.get(
        Json.decode[ActiveServer](text).mapFailure(error => BuildFailure(s"$file: ${error.getMessage}"))
      )
      address <- Abort.get(
        Address.of(active.uri).toRight(BuildFailure(s"$file: ${active.uri} is neither a Unix socket nor TCP."))
      )
    yield Server(address, active.tokenfilePath.map(Path(_)))
  end activeServer

  private def open(address: Address)(using Frame): Connection < (Async & Scope & Abort[NotRunning]) =
    val location = address match
      case Address.Unix(socket)    => socket.toString
      case Address.Tcp(host, port) => s"$host:$port"
    Abort.recover[NetException](error =>
      Abort.fail(NotRunning(s"No sbt server answers at $location for $workspace: ${error.getMessage}."))
    )(
      Scope.acquireRelease(
        Sync.Unsafe.defer:
          val connecting = address match
            case Address.Unix(socket)    => NetPlatform.transport.connectUnix(socket.toString)
            case Address.Tcp(host, port) => NetPlatform.transport.connect(host, port)
          connecting.safe.get
      )(connection => Sync.Unsafe.defer(connection.close()))
    )
  end open

  /** sbt answers compile errors with a status, and fails a request it can't run. */
  private def runCompile(handler: JsonRpcHandler, command: String)(using
      Frame
  ): CompileStatus < (Async & Abort[BuildFailure]) =
    def failed(error: JsonRpcError | Closed): CompileStatus < Abort[BuildFailure] =
      error match
        case error: JsonRpcInternalError => CompileStatus.Failed(internalErrorMessage(error))
        // sbt rejects an unknown command with an empty message.
        case _: JsonRpcError => Abort.fail(BuildFailure(s"sbt couldn't run $command."))
        case _: Closed       => Abort.fail(closedConnection)
    Abort.recover[JsonRpcError | Closed](failed)(
      handler
        .call[ExecParams, CompileResult]("sbt/exec", ExecParams(command))
        .map(result => compileStatus(result.statusCode))
    )

  /** sbt fails a command whose task fails with its message, and an unknown command with an empty one. Interrupted
    * before sbt replies, cancels the command in sbt.
    */
  private def execute(session: Session, commandLine: String)(using
      Frame
  ): CommandStatus < (Async & Abort[BuildFailure]) =
    def failed(error: JsonRpcError | Closed): CommandStatus < Abort[BuildFailure] =
      error match
        case error: JsonRpcInternalError => CommandStatus.Failed(internalErrorMessage(error))
        case _: JsonRpcError             => CommandStatus.Rejected
        case _: Closed                   => Abort.fail(closedConnection)
    // sbt refuses unless a task of this connection runs, so its refusal is ignored.
    val cancel: Unit < Async =
      Abort
        .run[JsonRpcError | Closed](
          session.handler
            .call[CancelRequestParams, Structure.Value]("sbt/cancelRequest", CancelRequestParams.ownCommand)
        )
        .unit
    // Closes before the outer scope, which closes the connection.
    Scope.run:
      Scope
        .ensure:
          case Present(Result.Panic(_)) => cancel
          case _                        => Kyo.unit
        .andThen(
          Abort.recover[JsonRpcError | Closed](failed)(
            session.handler
              .call[ExecParams, Structure.Value]("sbt/exec", ExecParams(commandLine))
              .andThen(CommandStatus.Finished)
          )
        )
  end execute

  /** sbt answers failed tests with a status, and fails a request it can't run. */
  private def runTests(handler: JsonRpcHandler, command: String)(using
      Frame
  ): TestStatus < (Async & Abort[BuildFailure]) =
    def failed(error: JsonRpcError | Closed): TestStatus < Abort[BuildFailure] =
      error match
        case error: JsonRpcInternalError => TestStatus.Rejected(internalErrorMessage(error))
        case _: JsonRpcError             => Abort.fail(BuildFailure("sbt couldn't run the tests."))
        case _: Closed                   => Abort.fail(closedConnection)
    Abort.recover[JsonRpcError | Closed](failed)(
      handler
        .call[ExecParams, TestResult]("sbt/exec", ExecParams(command))
        .map(result => testStatus(result.statusCode))
    )

  /** Keeps every line sbt logs, passing each to `onLog`. */
  private def logged(log: AtomicRef[Chunk[LogLine]], onLog: LogLine => Unit < Sync)(envelope: JsonRpcEnvelope)(using
      Frame
  ): Unit < Sync =
    envelope match
      case _ if startsCommand(envelope)                                => log.set(Chunk.empty)
      case JsonRpcNotification("build/logMessage", Present(params), _) =>
        Structure.decode[LogMessageParams](params) match
          case Result.Success(message) =>
            val line = logLine(message.`type`, message.message)
            log.updateAndGet(_.append(line)).andThen(onLog(line))
          case _ => ()
      case _ => ()

  /** Keeps the command's diagnostics and one-line logged errors, and passes its task messages to `onProgress`.
    * `started` is set once the command starts.
    */
  private def received(
      store: DiagnosticsStore,
      loggedErrors: AtomicRef[Chunk[String]],
      started: AtomicBoolean,
      onProgress: String => Unit < Sync
  )(envelope: JsonRpcEnvelope)(using Frame): Unit < Sync =
    envelope match
      // sbt 2 logs the start again just before it replies to a plain command.
      case _ if startsCommand(envelope) =>
        started
          .compareAndSet(false, true)
          .map(first => if first then store.clear.andThen(loggedErrors.set(Chunk.empty)) else Kyo.unit)
      case JsonRpcNotification("build/taskStart" | "build/taskProgress" | "build/taskFinish", Present(params), _) =>
        Structure.decode[TaskParams](params) match
          case Result.Success(TaskParams(Present(message))) => onProgress(message)
          case _                                            => ()
      case JsonRpcNotification("build/logMessage", Present(params), _) =>
        Structure.decode[LogMessageParams](params) match
          case Result.Success(LogMessageParams(1, message)) if !message.contains('\n') =>
            val plain = Colors.strip(message)
            if tally.matches(plain) then Kyo.unit else loggedErrors.updateAndGet(_.append(plain)).unit
          case _ => ()
      case _ => store.record(envelope)

  private def ask[In: Schema, Out: Schema](handler: JsonRpcHandler, method: String, params: In, request: String)(using
      Frame
  ): Out < (Async & Abort[BuildFailure]) =
    def failed(error: JsonRpcError | Closed): BuildFailure =
      error match
        // kyo drops sbt's message from invalid-params replies.
        case _: JsonRpcInvalidParamsError => BuildFailure(s"sbt rejected $request.")
        case error: JsonRpcInternalError  =>
          BuildFailure(s"sbt couldn't answer $request: ${internalErrorMessage(error)}")
        case error: JsonRpcError => BuildFailure(s"sbt couldn't answer $request: ${error.message}")
        case _: Closed           => closedConnection
    Abort.recover[JsonRpcError | Closed](error => Abort.fail(failed(error)))(handler.call[In, Out](method, params))

  private def closedConnection: BuildFailure = BuildFailure(s"The sbt server of $workspace closed the connection.")
end SbtServerBuild

object SbtServerBuild:
  /** No sbt answers, so starting one may help. */
  private final case class NotRunning(message: String)

  /** An open connection, whose requests have IDs `kometa-1`, `kometa-2` and so on, in order. */
  private final class Session(val handler: JsonRpcHandler, sent: AtomicLong, listening: AtomicRef[Listening]):
    def nextId(using Frame): String < Sync = sent.get.map(count => s"kometa-${count + 1}")

    /** `onReceived` sees nothing after the next request's reply, as sbt 1 sends the next command's events too. */
    def untilNextReply(using Frame): Unit < Sync =
      nextId.map(id => listening.set(Listening.UntilReply(JsonRpcId(id))))

  /** Whether a connection's `onReceived` still sees envelopes. */
  private enum Listening:
    case Always
    case UntilReply(id: JsonRpcId)
    case Replied

  /** The sbt that `project/target/active.json` names; `tokenFile` when it checks tokens, as over TCP. */
  private final case class Server(address: Address, tokenFile: Maybe[Path])

  /** sbtn's limit. */
  private val handshakeAttempts = 3

  /** sbt logs this to a connection as its command starts. sbt 1 sends every command's events to every connection. */
  private def startsCommand(envelope: JsonRpcEnvelope): Boolean =
    envelope match
      case JsonRpcNotification("build/logMessage", Present(params), _) =>
        Structure.decode[LogMessageParams](params) match
          case Result.Success(LogMessageParams(4, "Processing sbt/exec")) => true
          case _                                                          => false
      case _ => false

  // sbt also logs each diagnostic, over several lines, and zinc's tally.
  private val tally = "\\S+ errors? found".r

  // kyo RC7 prefixes a received -32603 message once per decode; sbt sends task failures as -32603.
  private val internalErrorPrefix = "^(Internal error during internal operation: )+".r

  private[sbt] def internalErrorMessage(error: JsonRpcInternalError): String =
    Colors.strip(internalErrorPrefix.replaceFirstIn(error.message, ""))

  private[sbt] def compileStatus(statusCode: Int): CompileStatus = statusCode match
    case 1 => CompileStatus.Ok
    case 3 => CompileStatus.Cancelled
    case _ => CompileStatus.Error

  private[sbt] def testStatus(statusCode: Int): TestStatus = statusCode match
    case 1 => TestStatus.Passed
    case 3 => TestStatus.Cancelled
    case _ => TestStatus.Failed

  /** `scalafmtOnly` on the project holding one of `files`, or on the root when only the sbt build holds them: an input
    * task runs in every project the given one aggregates.
    */
  private def formatCommand(
      files: Chunk[Path],
      targets: Chunk[Target],
      held: Chunk[domain.ModuleSources],
      rootProject: Maybe[String]
  ): Either[BuildFailure, String] =
    val (sbtBuild, code) = targets.partition(_.isSbtBuild)
    val owners =
      files.flatMap(file => ModuleSources.moduleOf(file, code, held).flatMap(owner => Target.project(owner.id)).toChunk)
    val project = owners.headMaybe match
      case Present(owner) => Right(owner)
      case Absent         =>
        files.find(file => ModuleSources.moduleOf(file, sbtBuild, held).isEmpty) match
          case Some(file) => Left(BuildFailure(s"No module holds $file."))
          case None       => root(rootProject)
    project.map(name => files.map(quoted).mkString(s"$name/scalafmtOnly ", " ", ""))
  end formatCommand

  private def root(rootProject: Maybe[String]): Either[BuildFailure, String] =
    rootProject.fold(Left(BuildFailure("sbt lists no root project.")))(Right(_))

  /** Double-quoted for sbt's parser; kyo paths hold no `\` to escape. */
  private def quoted(path: Path): String =
    "\"" + path.toString.replace("\"", "\\\"") + "\""

  /** A `build/logMessage` of `messageType` 1 error, 2 warning, 3 info or 4 log. */
  private def logLine(messageType: Int, message: String): LogLine =
    val level = messageType match
      case 1 => LogLevel.Error
      case 2 => LogLevel.Warning
      case 3 => LogLevel.Info
      case _ => LogLevel.Log
    LogLine(level, Colors.strip(message))

  /** sbt's `reply` says only e.g. `Type error in expression`, so each error `published` follows it as a line. */
  private[sbt] def reloadFailure(reply: String, published: Chunk[FileDiagnostics]): String =
    val errors = published.flatMap: file =>
      val location = FileUri.toPath(file.fileUri).fold(file.fileUri.value)(_.toString)
      file.diagnostics
        .filter(_.severity == Severity.Error)
        .map: diagnostic =>
          s"$location:${diagnostic.start.line.oneBased}:${diagnostic.start.character.oneBased}: ${diagnostic.message}"
    (reply +: errors).mkString("\n")

  /** Handles envelopes in wire order, so a reply can't overtake the notifications before it. Repairs `null` results. */
  private final class Tapped(transport: JsonRpcTransport, onReceived: JsonRpcEnvelope => Unit < Sync)
      extends JsonRpcTransport:
    def send(envelope: JsonRpcEnvelope)(using Frame): Unit < (Async & Abort[Closed | JsonRpcError]) =
      transport.send(envelope)
    def incoming(using Frame): Stream[JsonRpcEnvelope, Async & Abort[Closed]] =
      transport.incoming.map(NullResult.repair(_)).tap(onReceived)
    def close(using Frame): Unit < Async = transport.close

  private final class SocketWire(connection: Connection) extends JsonRpcWireTransport:
    def send(bytes: Chunk[Byte])(using Frame): Unit < (Async & Abort[Closed]) =
      connection.outbound.safe.put(Span.from(bytes.toArray))
    def incoming(using Frame): Stream[Chunk[Byte], Async & Abort[Closed]] =
      connection.inbound.safe.streamUntilClosed().map(span => Chunk.from(span.toArray))
    def close(using Frame): Unit < Async = Sync.Unsafe.defer(connection.close())
end SbtServerBuild
