package kometa.server

import java.net.URI
import kometa.Build
import kometa.BuildFailure
import kometa.CompileStatus
import kometa.Compiled
import kometa.FileDiagnostics
import kometa.Module
import kometa.ModuleId
import kometa.Platform
import kometa.bsp.BspClient
import kometa.bsp.DiagnosticsStore
import kyo.*
import kyo.net.Connection
import kyo.net.NetException
import kyo.net.NetPlatform
import scala.util.Try

/** The build as the workspace's running sbt answers on its own socket, without BSP. Lists sbt projects only: no test
  * configurations and no build definition. A module's ID is its project ID, and compiling it compiles `Compile`.
  */
private[server] final class SbtServerBuild(workspace: Path) extends Build:
  import SbtServerBuild.*

  def modules(using Frame): Chunk[Module] < (Async & Abort[BuildFailure]) =
    Scope.run:
      for
        handler <- connect(onReceived = _ => ())
        projects <- projectIds(handler)
        modules <- Kyo.foreach(projects)(project =>
          platform(handler, project).map: platform =>
            val baseName = Platform.unsuffixed(project).getOrElse(project)
            Module(ModuleId(project), project, baseName, platform, isSbtBuild = false)
        )
      yield modules

  /** A fresh connection gets sbt's stored diagnostics again, so each compile opens one. */
  def compile(modules: Chunk[ModuleId], onProgress: String => Unit < Sync)(using
      Frame
  ): (Compiled, Chunk[FileDiagnostics]) < (Async & Abort[BuildFailure]) =
    val command = modules.map(module => s"${module.value}/Compile/compile").mkString("all ", " ", "")
    Scope.run:
      for
        store <- DiagnosticsStore.init
        loggedErrors <- AtomicRef.init(Chunk.empty[String])
        handler <- connect(received(store, loggedErrors, onProgress))
        _ <- onProgress(s"Compiling ${Compile.counted(modules.size, "module")}")
        status <- exec(handler, command)
        logged <- loggedErrors.get
        diagnostics <- store.snapshot
      yield
        // sbt also logs the failure it replies with.
        val shown = status match
          case CompileStatus.Failed(message) => logged.filterNot(_ == message)
          case _                             => logged
        (Compiled(status, shown), diagnostics)
  end compile

  /** `onReceived` sees each envelope sbt sends, in wire order, before the handler does. */
  private def connect(onReceived: JsonRpcEnvelope => Unit < Sync)(using
      Frame
  ): JsonRpcHandler < (Async & Scope & Abort[BuildFailure]) =
    for
      socket <- socketPath
      connection <- open(socket)
      transport <- JsonRpcTransport.fromWire(SocketWire(connection), JsonRpcFramer.contentLength)
      handler <- JsonRpcHandler.init(Tapped(transport, onReceived))
      _ <- ask[Initialize, Structure.Value](
        handler,
        "initialize",
        Initialize(InitializationOptions(skipAnalysis = true)),
        request = "initialize"
      )
    yield handler

  private def socketPath(using Frame): Path < (Sync & Abort[BuildFailure]) =
    val file = workspace / "project" / "target" / "active.json"
    def unreadable(error: FileSystemException): BuildFailure =
      error match
        case _: FileNotFoundException => BuildFailure(s"No sbt server is running in $workspace. $startFirst")
        case _                        => BuildFailure(s"$file: ${error.getMessage}")
    for
      text <- Abort.recover[FileSystemException](error => Abort.fail(unreadable(error)))(Path.runReadOnly(file.read))
      active <- Abort.get(
        Json.decode[ActiveServer](text).mapFailure(error => BuildFailure(s"$file: ${error.getMessage}"))
      )
      socket <- Abort.get(localSocket(active.uri).toRight(BuildFailure(s"$file: ${active.uri} is not a Unix socket.")))
    yield socket

  private def open(socket: Path)(using Frame): Connection < (Async & Scope & Abort[BuildFailure]) =
    Abort.recover[NetException](error =>
      Abort.fail(BuildFailure(s"No sbt server answers at $socket for $workspace: ${error.getMessage}. $startFirst"))
    )(
      Scope.acquireRelease(Sync.Unsafe.defer(NetPlatform.transport.connectUnix(socket.toString).safe.get))(connection =>
        Sync.Unsafe.defer(connection.close())
      )
    )

  /** Completing `project ` lists the root build's project IDs, plus `/` and `{<build URI>}`. */
  private def projectIds(handler: JsonRpcHandler)(using Frame): Chunk[String] < (Async & Abort[BuildFailure]) =
    ask[CompletionParams, CompletionResult](
      handler,
      "sbt/completion",
      CompletionParams("project "),
      request = "the project list"
    ).map(_.items.collect { case s"project $id" if id != "/" && !id.startsWith("{") => id })

  /** sbt 2's `platform` setting: `jvm`, `sjs1` or `native0.5`. */
  private def platform(handler: JsonRpcHandler, project: String)(using
      Frame
  ): Platform < (Async & Abort[BuildFailure]) =
    val key = s"$project/platform"
    ask[SettingParams, SettingResult](handler, "sbt/setting", SettingParams(key), request = s"the setting $key").map:
      setting =>
        Abort.get(setting.value match
          case "jvm"       => Right(Platform.Jvm)
          case s"sjs$_"    => Right(Platform.Js)
          case s"native$_" => Right(Platform.Native)
          case other       => Left(BuildFailure(s"sbt says $project runs on $other, a platform Kometa doesn't know.")))

  /** sbt fails a failed task's command with an internal error. */
  private def exec(handler: JsonRpcHandler, command: String)(using
      Frame
  ): CompileStatus < (Async & Abort[BuildFailure]) =
    def failed(error: JsonRpcError | Closed): CompileStatus < Abort[BuildFailure] =
      error match
        case error: JsonRpcInternalError => CompileStatus.Failed(BspClient.internalErrorMessage(error))
        // sbt rejects an unknown project or key with an empty message.
        case _: JsonRpcError => Abort.fail(BuildFailure(s"sbt couldn't run $command."))
        case _: Closed       => Abort.fail(closedConnection)
    Abort.recover[JsonRpcError | Closed](failed)(
      handler
        .call[ExecParams, ExecResult]("sbt/exec", ExecParams(command))
        .map(result => if result.exitCode == 0 then CompileStatus.Ok else CompileStatus.Error)
    )

  /** Keeps the command's diagnostics and one-line logged errors, and passes its task messages to `onProgress`. */
  private def received(
      store: DiagnosticsStore,
      loggedErrors: AtomicRef[Chunk[String]],
      onProgress: String => Unit < Sync
  )(envelope: JsonRpcEnvelope)(using Frame): Unit < Sync =
    envelope match
      case JsonRpcNotification("build/taskStart" | "build/taskProgress" | "build/taskFinish", Present(params), _) =>
        Structure.decode[TaskParams](params) match
          case Result.Success(TaskParams(Present(message))) => onProgress(message)
          case _                                            => ()
      case JsonRpcNotification("build/logMessage", Present(params), _) =>
        Structure.decode[LogMessageParams](params) match
          case Result.Success(LogMessageParams(1, message)) if !message.contains('\n') && !tally.matches(message) =>
            loggedErrors.updateAndGet(_.append(message)).unit
          case _ => ()
      case _ => store.record(envelope)

  private def ask[In: Schema, Out: Schema](handler: JsonRpcHandler, method: String, params: In, request: String)(using
      Frame
  ): Out < (Async & Abort[BuildFailure]) =
    def failed(error: JsonRpcError | Closed): BuildFailure =
      error match
        // kyo drops sbt's message from invalid-params replies.
        case _: JsonRpcInvalidParamsError => BuildFailure(s"sbt rejected $request.")
        case error: JsonRpcError          => BuildFailure(s"sbt couldn't answer $request: ${error.message}")
        case _: Closed                    => closedConnection
    Abort.recover[JsonRpcError | Closed](error => Abort.fail(failed(error)))(handler.call[In, Out](method, params))

  private def closedConnection: BuildFailure = BuildFailure(s"The sbt server of $workspace closed the connection.")

  private def startFirst: String = s"Start sbt in $workspace first; Kometa doesn't start it for this workspace."
end SbtServerBuild

private[server] object SbtServerBuild:
  final case class ActiveServer(uri: String) derives Schema
  final case class InitializationOptions(skipAnalysis: Boolean) derives Schema
  final case class Initialize(initializationOptions: InitializationOptions) derives Schema
  final case class CompletionParams(query: String) derives Schema
  final case class CompletionResult(items: Chunk[String]) derives Schema
  final case class SettingParams(setting: String) derives Schema
  final case class SettingResult(value: String) derives Schema
  final case class ExecParams(commandLine: String) derives Schema
  final case class ExecResult(exitCode: Int) derives Schema

  /** Params of `build/taskStart`, `build/taskProgress` and `build/taskFinish`. */
  final case class TaskParams(message: Maybe[String] = Absent) derives Schema

  /** `type`: 1 error, 2 warning, 3 info, 4 log. */
  final case class LogMessageParams(`type`: Int, message: String) derives Schema

  // sbt also logs each diagnostic, over several lines, and zinc's tally.
  private val tally = "\\S+ errors? found".r

  /** sbt writes `local:///<escaped path>`. */
  def localSocket(uri: String): Option[Path] =
    Try(URI(uri)).toOption
      .filter(_.getScheme == "local")
      .flatMap(parsed => Option(parsed.getPath))
      .filter(_.startsWith("/"))
      .map(Path(_))

  /** Handles envelopes in wire order, so a reply can't overtake the notifications before it. */
  private final class Tapped(transport: JsonRpcTransport, onReceived: JsonRpcEnvelope => Unit < Sync)
      extends JsonRpcTransport:
    def send(envelope: JsonRpcEnvelope)(using Frame): Unit < (Async & Abort[Closed | JsonRpcError]) =
      transport.send(envelope)
    def incoming(using Frame): Stream[JsonRpcEnvelope, Async & Abort[Closed]] = transport.incoming.tap(onReceived)
    def close(using Frame): Unit < Async = transport.close

  private final class SocketWire(connection: Connection) extends JsonRpcWireTransport:
    def send(bytes: Chunk[Byte])(using Frame): Unit < (Async & Abort[Closed]) =
      connection.outbound.safe.put(Span.from(bytes.toArray))
    def incoming(using Frame): Stream[Chunk[Byte], Async & Abort[Closed]] =
      connection.inbound.safe.streamUntilClosed().map(span => Chunk.from(span.toArray))
    def close(using Frame): Unit < Async = Sync.Unsafe.defer(connection.close())
end SbtServerBuild
