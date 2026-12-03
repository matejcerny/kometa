package kometa.server

import kometa.BuildFailure
import kometa.CompileStatus
import kometa.Compiled
import kometa.Diagnostic
import kometa.FileDiagnostics
import kometa.Module
import kometa.ModuleId
import kometa.Platform
import kometa.Position
import kometa.Severity
import kyo.*
import kyo.test.*

class SbtServerBuildTest extends Test[Any]:
  private val projects =
    """{"items":["project {file:/work/}","project lib","project /","project libJS","project libNative","project web"]}"""

  private val platforms = Map("lib" -> "jvm", "libJS" -> "sjs1", "libNative" -> "native0.5", "web" -> "sjs1")

  private val failure = "(lib / Compile / compileIncremental) Compilation failed"

  private val typeMismatch = Diagnostic(Position(0, 29), Position(0, 30), Severity.Error, "Found: Int")

  /** What the fake sbt does for a command line: push `notifications` (method, JSON params), then reply with an exit
    * code, or with an error's code and message.
    */
  private final case class Run(notifications: Chunk[(String, String)], reply: Either[(Int, String), Int])

  "lists each project of the root build with its platform" in:
    withSbt(platforms): workspace =>
      Abort
        .run[BuildFailure](SbtServerBuild(workspace).modules)
        .map: result =>
          val expected = Chunk(
            Module(ModuleId("lib"), "lib", baseName = "lib", Platform.Jvm, isSbtBuild = false),
            Module(ModuleId("libJS"), "libJS", baseName = "lib", Platform.Js, isSbtBuild = false),
            Module(ModuleId("libNative"), "libNative", baseName = "lib", Platform.Native, isSbtBuild = false),
            Module(ModuleId("web"), "web", baseName = "web", Platform.Js, isSbtBuild = false)
          )
          assert(result == Result.succeed(expected), result.toString)

  "a platform Kometa doesn't know fails" in:
    withSbt(platforms.updated("web", "wasm1")): workspace =>
      Abort
        .run[BuildFailure](SbtServerBuild(workspace).modules)
        .map: result =>
          val expected = BuildFailure("sbt says web runs on wasm1, a platform Kometa doesn't know.")
          assert(result == Result.fail(expected), result.toString)

  "sbt rejecting a setting query fails with its message" in:
    withSbt(platforms - "web"): workspace =>
      Abort
        .run[BuildFailure](SbtServerBuild(workspace).modules)
        .map: result =>
          val expected = BuildFailure("sbt rejected the setting web/platform.")
          assert(result == Result.fail(expected), result.toString)

  "a compile error is reported at its position, with sbt's failure" in:
    val run = Run(
      Chunk(publish(reset = false, typeMismatch), publish(reset = true, typeMismatch)),
      reply = Left(-32603 -> failure)
    )
    withSbt(platforms, Map("all lib/Compile/compile" -> run)): workspace =>
      compile(workspace, "lib").map: result =>
        val expected = (
          Compiled(CompileStatus.Failed(failure), loggedErrors = Chunk.empty),
          Chunk(FileDiagnostics("file:/work/#lib/Compile", "file:///work/lib/Lib.scala", Chunk(typeMismatch)))
        )
        assert(result == Result.succeed(expected), result.toString)

  "logged errors keep one-line errors, but not sbt's failure, zinc's tally or a diagnostic" in:
    val run = Run(
      Chunk(
        log(failure),
        log("one error found"),
        log("-- [E007] Type Mismatch Error: Lib.scala:1:29\\n1 |object Lib"),
        log("No warnings can be incurred under -Werror.")
      ),
      reply = Left(-32603 -> failure)
    )
    withSbt(platforms, Map("all lib/Compile/compile" -> run)): workspace =>
      compile(workspace, "lib").map: result =>
        val expected = Compiled(CompileStatus.Failed(failure), Chunk("No warnings can be incurred under -Werror."))
        assert(result.map(_(0)) == Result.succeed(expected), result.toString)

  "a reset clears the file's errors" in:
    val run = Run(Chunk(publish(reset = false, typeMismatch), publish(reset = true)), reply = Right(0))
    withSbt(platforms, Map("all lib/Compile/compile" -> run)): workspace =>
      compile(workspace, "lib").map: result =>
        val expected = (Compiled(CompileStatus.Ok, loggedErrors = Chunk.empty), Chunk.empty[FileDiagnostics])
        assert(result == Result.succeed(expected), result.toString)

  "a nonzero exit code is a compile error" in:
    withSbt(platforms, Map("all lib/Compile/compile" -> Run(Chunk.empty, reply = Right(1)))): workspace =>
      compile(workspace, "lib").map: result =>
        assert(result.map(_(0).status) == Result.succeed(CompileStatus.Error), result.toString)

  "several modules compile in one command, passing sbt's task messages on" in:
    val tasks = Chunk(
      "build/taskStart" -> """{"taskId":{"id":"16"},"message":"Compiling lib","dataKind":"compile-task"}""",
      "build/taskProgress" -> """{"taskId":{"id":"16"}}""",
      "build/taskFinish" -> """{"taskId":{"id":"16"},"message":"Compiled lib","status":1}"""
    )
    val commands = Map("all lib/Compile/compile libJS/Compile/compile" -> Run(tasks, reply = Right(0)))
    withSbt(platforms, commands): workspace =>
      for
        progress <- AtomicRef.init(Chunk.empty[String])
        result <- Abort.run[BuildFailure](
          SbtServerBuild(workspace).compile(
            Chunk(ModuleId("lib"), ModuleId("libJS")),
            onProgress = message => progress.updateAndGet(_.append(message)).unit
          )
        )
        messages <- progress.get
      yield assert(
        result.map(_(0).status) == Result.succeed(CompileStatus.Ok) &&
          messages == Chunk("Compiling 2 modules", "Compiling lib", "Compiled lib"),
        s"$result $messages"
      )

  "a task sbt can't run fails the tool, not the compile" in:
    withSbt(platforms): workspace =>
      compile(workspace, "nope").map: result =>
        val expected = BuildFailure("sbt couldn't run all nope/Compile/compile.")
        assert(result == Result.fail(expected), result.toString)

  "without a running sbt it says to start one" in:
    for
      workspace <- Path.run(Path.tempDir("kometa-sbt"))
      result <- Abort.run[BuildFailure](SbtServerBuild(workspace).modules)
    yield assert(
      result.failure.exists(_.message.startsWith(s"No sbt server is running in $workspace. Start sbt")),
      result.toString
    )

  "a socket nobody listens on says to start sbt" in:
    for
      workspace <- Path.run(Path.tempDir("kometa-sbt"))
      _ <- activeJson(workspace, workspace / "sock")
      result <- Abort.run[BuildFailure](SbtServerBuild(workspace).modules)
    yield assert(
      result.failure.exists(_.message.startsWith(s"No sbt server answers at ${workspace / "sock"} for $workspace")),
      result.toString
    )

  "the socket path is the local URI's, unescaped" in:
    val socket = SbtServerBuild.localSocket("local:///Users/me/my%20sbt/sock")
    val named = SbtServerBuild.localSocket("tcp://127.0.0.1:5000")
    assert(socket == Some(Path("/Users/me/my sbt/sock")) && named.isEmpty, s"$socket $named")

  private def compile(workspace: Path, project: String)(using
      Frame
  ): Result[BuildFailure, (Compiled, Chunk[FileDiagnostics])] < Async =
    Abort.run[BuildFailure](SbtServerBuild(workspace).compile(Chunk(ModuleId(project)), onProgress = _ => ()))

  /** A `build/publishDiagnostics` of `diagnostics` for `lib`'s `Lib.scala`. */
  private def publish(reset: Boolean, diagnostics: Diagnostic*): (String, String) =
    val published = diagnostics
      .map: diagnostic =>
        val start = diagnostic.start
        val end = diagnostic.end
        s"""{"range":{"start":{"line":${start.line},"character":${start.character}},""" +
          s""""end":{"line":${end.line},"character":${end.character}}},""" +
          s""""severity":1,"source":"sbt","message":"${diagnostic.message}","relatedInformation":[]}"""
      .mkString("[", ",", "]")
    "build/publishDiagnostics" ->
      ("""{"textDocument":{"uri":"file:///work/lib/Lib.scala"},"buildTarget":{"uri":"file:/work/#lib/Compile"},""" +
        s""""diagnostics":$published,"reset":$reset}""")

  /** A `build/logMessage` of an error. */
  private def log(message: String): (String, String) =
    "build/logMessage" -> s"""{"type":1,"message":"$message"}"""

  /** Runs `use` in a workspace whose sbt answers `platform` from `platforms` and rejects other projects, and runs
    * `commands`, rejecting other command lines.
    */
  private def withSbt[A](platforms: Map[String, String], commands: Map[String, Run] = Map.empty)(
      use: Path => A < (Async & Abort[Any])
  )(using Frame): A < (Async & Scope & Abort[Any]) =
    for
      workspace <- Path.run(Path.tempDir("kometa-sbt"))
      socket = workspace / "sock"
      _ <- serve(socket, platforms, commands)
      _ <- activeJson(workspace, socket)
      result <- use(workspace)
    yield result

  /** Returns once the socket listens, so a client can't connect between bind and listen. */
  private def serve(socket: Path, platforms: Map[String, String], commands: Map[String, Run])(using
      Frame
  ): Unit < (Async & Scope & Abort[Any]) =
    val setting = JsonRpcRoute.request[SbtServerBuild.SettingParams, Structure.Value]("sbt/setting"): (params, _) =>
      params.setting match
        case s"$project/platform" if platforms.contains(project) =>
          Structure.Value.Record(Chunk("value" -> Structure.Value.Str(platforms(project))))
        case _ => Abort.fail(JsonRpcCustomError(-32602, "Not a valid key: platform"))
    def exec(handler: Promise[JsonRpcHandler, Any]) =
      JsonRpcRoute.request[SbtServerBuild.ExecParams, Structure.Value]("sbt/exec"): (params, _) =>
        commands.get(params.commandLine) match
          case Some(run) =>
            handler.get
              .map: server =>
                Kyo.foreachDiscard(run.notifications): (method, params) =>
                  Abort.run[Closed](server.notify(method, json(params))).unit
              .andThen:
                run.reply match
                  case Right(exitCode)       => json(s"""{"status":"Done","exitCode":$exitCode}""")
                  case Left((code, message)) => Abort.fail(JsonRpcCustomError(code, message))
          case None => Abort.fail(JsonRpcCustomError(-33000, ""))
    for
      transport <- JsonRpcTransport.unixDomain(socket, JsonRpcFramer.contentLength)
      handler <- Promise.init[JsonRpcHandler, Any]
      server <- JsonRpcHandler.init(
        transport,
        JsonRpcRoute.request[Structure.Value, Structure.Value]("initialize")((_, _) => json("""{"capabilities":{}}""")),
        JsonRpcRoute.request[Structure.Value, Structure.Value]("sbt/completion")((_, _) => json(projects)),
        setting,
        exec(handler)
      )
      _ <- handler.complete(Result.succeed(server))
    yield ()
  end serve

  private def activeJson(workspace: Path, socket: Path)(using Frame): Unit < (Sync & Abort[FileSystemException]) =
    val target = workspace / "project" / "target"
    Path.run(target.mkDir.andThen((target / "active.json").write(s"""{"uri":"local://$socket","serverId":"x"}""")))

  private def json(text: String)(using Frame): Structure.Value = Json.decode[Structure.Value](text).getOrThrow
end SbtServerBuildTest
