package kometa.sbt

import kometa.domain.{
  Artifact,
  BuildFailure,
  ClassName,
  ColumnIndex,
  CommandStatus,
  CompileStatus,
  Compiled,
  Diagnostic,
  FileDiagnostics,
  FileUri,
  FormatStatus,
  Formatted,
  LineIndex,
  LogLevel,
  LogLine,
  Module,
  ModuleClasspath,
  ModuleId,
  ModuleName,
  ModuleTests,
  Platform,
  Position,
  Ran,
  ScalaSources,
  ScalaVersion,
  Severity,
  SourceEntry,
  SourcesJar,
  TestStatus,
  Tested,
  Version
}
import kometa.sbt.FakeSbtServer.Run
import kometa.sbt.domain.Address
import kyo.*
import kyo.test.*

class SbtServerBuildTest extends Test[Any]:
  /** sbt's reply to `bspWorkspaceBuildTargets`, with `more` targets last; sbt reports every target as JVM. */
  private def listing(more: String*): String =
    def scala(id: String, name: String): String =
      val folder = id.takeWhile(_ != '/')
      val tags = if id.endsWith("/Test") then """["test"]""" else "[]"
      s"""{"id":{"uri":"file:/work/#$id"},"displayName":"$name","baseDirectory":"file:/work/$folder/",""" +
        s""""tags":$tags,"dataKind":"scala","data":{"scalaVersion":"3.9.0","platform":1}}"""
    val build = """{"id":{"uri":"file:/work/#root-build"},"displayName":"root-build","dataKind":"sbt",""" +
      """"data":{"scalaBuildTarget":{"scalaVersion":"3.8.3","platform":1}}}"""
    Chunk(
      scala("lib/Compile", "lib"),
      scala("lib/Test", "lib-test"),
      scala("libJS/Compile", "libJS"),
      scala("web/Compile", "web"),
      build
    ).appendedAll(more).mkString("""{"targets":[""", ",", "]}")
  end listing

  private val targets = listing()

  /** `targets` and the root project, based in the build's folder. */
  private val rootedTargets = listing(
    """{"id":{"uri":"file:/work/#root/Compile"},"displayName":"root","baseDirectory":"file:/work/","tags":[],""" +
      """"dataKind":"scala","data":{"scalaVersion":"3.9.0","platform":1}}"""
  )

  private val allSources = "bspBuildTargetSources file:/work/#lib/Compile file:/work/#lib/Test " +
    "file:/work/#libJS/Compile file:/work/#web/Compile file:/work/#root-build"

  private val rootedSources = s"$allSources file:/work/#root/Compile"

  private val jsSources = "bspBuildTargetSources file:/work/#libJS/Compile"

  /** sbt's reply to `bspBuildTargetSources`, for each target its folders under `/work/lib`. */
  private def sources(targets: (String, Chunk[String])*): String =
    targets
      .map: (id, folders) =>
        val entries = folders.map(folder => s"""{"uri":"file:///work/lib/$folder/","kind":2,"generated":false}""")
        entries.mkString(s"""{"target":{"uri":"file:/work/#$id"},"sources":[""", ",", "]}")
      .mkString("""{"items":[""", ",", "]}")

  private val crossSources = Map(
    allSources -> sources(
      "lib/Compile" -> Chunk("shared/src", "jvm/src"),
      "libJS/Compile" -> Chunk("shared/src", "js/src")
    ),
    jsSources -> sources("libJS/Compile" -> Chunk("shared/src", "js/src"))
  )

  private val failure = "(lib / Compile / compileIncremental) Compilation failed"

  private val typeMismatch = Diagnostic(
    Position(LineIndex(0), ColumnIndex(29)),
    Position(LineIndex(0), ColumnIndex(30)),
    Severity.Error,
    "Found: Int"
  )

  /** The `bspBuildTargetCompile` command compiling `fragments`' targets. */
  private def compileCommand(fragments: String*): String =
    fragments.map(moduleId(_).value).mkString("bspBuildTargetCompile ", " ", "")

  /** The `bspBuildTargetTest` command running `classes` in `lib/Test`. */
  private def testCommand(classes: String*): String =
    val target = """{"uri":"file:/work/#lib/Test"}"""
    val names = classes.map(name => s"\"$name\"").mkString(",")
    s"""bspBuildTargetTest {"targets":[$target],"dataKind":"scala-test",""" +
      s""""data":{"testClasses":[{"target":$target,"classes":[$names]}]}}"""

  /** sbt's reply to `bspBuildTargetCompile` and `bspBuildTargetTest`. */
  private def statusReply(statusCode: Int): Either[(Int, String), String] =
    Right(s"""{"statusCode":$statusCode}""")

  "lists sbt's build targets, with the platform their name's suffix gives".ignoredOnNativeMac in:
    withSbt(): workspace =>
      Abort
        .run[BuildFailure](build(workspace).modules)
        .map: result =>
          def module(id: String, name: String, baseName: String, platform: Platform): Module =
            Module(
              moduleId(id),
              ModuleName(name),
              baseName,
              platform,
              isSbtBuild = id == "root-build",
              id.endsWith("/Test")
            )
          val expected = Chunk(
            module("lib/Compile", "lib", baseName = "lib", Platform.Jvm),
            module("lib/Test", "lib-test", baseName = "lib-test", Platform.Jvm),
            module("libJS/Compile", "libJS", baseName = "lib", Platform.Js),
            module("web/Compile", "web", baseName = "web", Platform.Jvm),
            module("root-build", "root-build", baseName = "root-build", Platform.Jvm)
          )
          assert(result == Result.succeed(expected), result.toString)

  "an sbt error listing the build targets fails the listing with its message".ignoredOnNativeMac in:
    val run = Run(Chunk.empty, reply = Left(-32603 -> "java.lang.RuntimeException: no build loaded"))
    withSbt(Map("bspWorkspaceBuildTargets" -> run)): workspace =>
      Abort
        .run[BuildFailure](build(workspace).modules)
        .map: result =>
          val expected =
            BuildFailure("sbt couldn't answer the build targets: java.lang.RuntimeException: no build loaded")
          assert(result == Result.fail(expected), result.toString)

  "a file belongs to the module whose sources hold it, a file shared across platforms to its JVM module".ignoredOnNativeMac in:
    for
      shared <- moduleOf("/work/lib/shared/src/A.scala", platform = Absent)
      js <- moduleOf("/work/lib/js/src/A.scala", platform = Absent)
      outside <- moduleOf("/work/web/src/A.scala", platform = Absent)
    yield assert(
      shared == Result.succeed(Present(moduleId("lib/Compile"))) &&
        js == Result.succeed(Present(moduleId("libJS/Compile"))) && outside == Result.succeed(Absent),
      s"$shared $js $outside"
    )

  "with a platform, a file belongs to that platform's module, and no modules means no sources asked".ignoredOnNativeMac in:
    for
      js <- moduleOf("/work/lib/shared/src/A.scala", Present(Platform.Js))
      native <- moduleOf("/work/lib/shared/src/A.scala", Present(Platform.Native))
    yield assert(
      js == Result.succeed(Present(moduleId("libJS/Compile"))) && native == Result.succeed(Absent),
      s"$js $native"
    )

  "an sbt error listing the sources fails with its message".ignoredOnNativeMac in:
    val run = Run(Chunk.empty, reply = Left(-32603 -> "java.lang.RuntimeException: boom"))
    moduleOf("/work/lib/js/src/A.scala", Present(Platform.Js), Map(jsSources -> run)).map: result =>
      val expected = BuildFailure("sbt couldn't answer the sources: java.lang.RuntimeException: boom")
      assert(result == Result.fail(expected), result.toString)

  "a compile error is reported at its position".ignoredOnNativeMac in:
    val run = Run(
      Chunk(publish(reset = false, typeMismatch), publish(reset = true, typeMismatch)),
      reply = statusReply(statusCode = 2)
    )
    withSbt(Map(compileCommand("lib/Compile") -> run)): workspace =>
      compile(workspace, "lib/Compile").map: result =>
        val expected = (
          Compiled(CompileStatus.Error, loggedErrors = Chunk.empty),
          Chunk(FileDiagnostics("file:/work/#lib/Compile", FileUri("file:///work/lib/Lib.scala"), Chunk(typeMismatch)))
        )
        assert(result == Result.succeed(expected), result.toString)

  "logged errors keep one-line errors, but not zinc's tally or a diagnostic".ignoredOnNativeMac in:
    val run = Run(
      Chunk(
        log("one error found"),
        log("-- [E007] Type Mismatch Error: Lib.scala:1:29\\n1 |object Lib"),
        log("No warnings can be incurred under -Werror.")
      ),
      reply = statusReply(statusCode = 2)
    )
    withSbt(Map(compileCommand("lib/Compile") -> run)): workspace =>
      compile(workspace, "lib/Compile").map: result =>
        val expected = Compiled(CompileStatus.Error, Chunk("No warnings can be incurred under -Werror."))
        assert(result.map(_(0)) == Result.succeed(expected), result.toString)

  "sbt failing the request fails the compile with its message, which isn't also a logged error".ignoredOnNativeMac in:
    val run = Run(Chunk(log(failure)), reply = Left(-32603 -> failure))
    withSbt(Map(compileCommand("lib/Compile") -> run)): workspace =>
      compile(workspace, "lib/Compile").map: result =>
        val expected = Compiled(CompileStatus.Failed(failure), loggedErrors = Chunk.empty)
        assert(result.map(_(0)) == Result.succeed(expected), result.toString)

  "a reset clears the file's errors".ignoredOnNativeMac in:
    val run =
      Run(Chunk(publish(reset = false, typeMismatch), publish(reset = true)), reply = statusReply(statusCode = 1))
    withSbt(Map(compileCommand("lib/Compile") -> run)): workspace =>
      compile(workspace, "lib/Compile").map: result =>
        val expected = (Compiled(CompileStatus.Ok, loggedErrors = Chunk.empty), Chunk.empty[FileDiagnostics])
        assert(result == Result.succeed(expected), result.toString)

  "a compile forgets the diagnostics and logged errors from before sbt starts it and after it replies, other commands' on sbt 1".ignoredOnNativeMac in:
    val other = "(slow / Compile / compileIncremental) Compilation failed"
    val run = Run(
      Chunk(publish(reset = true, typeMismatch), log(other), commandStart, log("Own error")),
      reply = statusReply(statusCode = 2),
      after = Chunk(commandStart, log(other), publish(reset = true, typeMismatch))
    )
    withSbt(Map(compileCommand("lib/Compile") -> run)): workspace =>
      compile(workspace, "lib/Compile").map: result =>
        val expected = (Compiled(CompileStatus.Error, Chunk("Own error")), Chunk.empty[FileDiagnostics])
        assert(result == Result.succeed(expected), result.toString)

  "several modules compile in one command naming their full target IDs, passing sbt's task messages on".ignoredOnNativeMac in:
    val tasks = Chunk(
      "build/taskStart" -> """{"taskId":{"id":"16"},"message":"Compiling lib","dataKind":"compile-task"}""",
      "build/taskProgress" -> """{"taskId":{"id":"16"}}""",
      "build/taskFinish" -> """{"taskId":{"id":"16"},"message":"Compiled lib","status":1}"""
    )
    val commands =
      Map(compileCommand("lib/Compile", "libJS/Compile") -> Run(tasks, reply = statusReply(statusCode = 1)))
    withSbt(commands): workspace =>
      for
        progress <- AtomicRef.init(Chunk.empty[String])
        result <- Abort.run[BuildFailure](
          build(workspace).compile(
            Chunk(moduleId("lib/Compile"), moduleId("libJS/Compile")),
            onProgress = message => progress.updateAndGet(_.append(message)).unit
          )
        )
        messages <- progress.get
      yield assert(
        result.map(_(0).status) == Result.succeed(CompileStatus.Ok) &&
          messages == Chunk("Compiling lib", "Compiled lib"),
        s"$result $messages"
      )

  "a task sbt can't run fails the tool, not the compile".ignoredOnNativeMac in:
    withSbt(): workspace =>
      compile(workspace, "nope/Compile").map: result =>
        val expected = BuildFailure(s"sbt couldn't run ${compileCommand("nope/Compile")}.")
        assert(result == Result.fail(expected), result.toString)

  "a command that finishes keeps its diagnostics and one-line logged errors, passing task messages on".ignoredOnNativeMac in:
    val run = Run(
      Chunk(
        log("other"),
        commandStart,
        "build/taskStart" -> """{"taskId":{"id":"7"},"message":"Compiling lib"}""",
        log("Own error"),
        log("one error found"),
        publish(reset = true, typeMismatch),
        // sbt 2 logs the start again before it replies.
        commandStart
      ),
      reply = Right("""{"status":"Done","channelName":"network-3","execId":"kometa-2","exitCode":0}""")
    )
    withSbt(Map("lib/doc" -> run)): workspace =>
      for
        progress <- AtomicRef.init(Chunk.empty[String])
        result <- Abort.run[BuildFailure](
          build(workspace).runCommand("lib/doc", onProgress = message => progress.updateAndGet(_.append(message)).unit)
        )
        messages <- progress.get
      yield
        val expected = (
          Ran(CommandStatus.Finished, Chunk("Own error")),
          Chunk(FileDiagnostics("file:/work/#lib/Compile", FileUri("file:///work/lib/Lib.scala"), Chunk(typeMismatch)))
        )
        assert(result == Result.succeed(expected) && messages == Chunk("Compiling lib"), s"$result $messages")

  "a failed task fails the command with sbt's message, which isn't also a logged error, even colored".ignoredOnNativeMac in:
    val colored = "(lib / Compile / \\u001b[31mcompileIncremental\\u001b[0m) Compilation failed"
    val run = Run(Chunk(log(colored), log("Own error")), reply = Left(-32603 -> failure))
    withSbt(Map("lib/compile" -> run)): workspace =>
      Abort
        .run[BuildFailure](build(workspace).runCommand("lib/compile", onProgress = _ => ()))
        .map: result =>
          val expected = Ran(CommandStatus.Failed(failure), Chunk("Own error"))
          assert(result.map(_(0)) == Result.succeed(expected), result.toString)

  "an unknown command is rejected, not a tool failure".ignoredOnNativeMac in:
    withSbt(): workspace =>
      Abort
        .run[BuildFailure](build(workspace).runCommand("nope", onProgress = _ => ()))
        .map: result =>
          val expected = (Ran(CommandStatus.Rejected, loggedErrors = Chunk.empty), Chunk.empty[FileDiagnostics])
          assert(result == Result.succeed(expected), result.toString)

  "an interrupted command is cancelled in sbt, on its connection".ignoredOnNativeMac in:
    for
      arrived <- Latch.init(1)
      cancelled <- Latch.init(1)
      run = Run(
        Chunk.empty,
        reply = Left(-32603 -> "Task cancelled"),
        arrived = arrived.release,
        untilCancelled = true,
        onCancel = cancelled.release
      )
      result <- withSbt(Map("lib/ask" -> run)): workspace =>
        Scope.run:
          for
            running <- Fiber.init(build(workspace).runCommand("lib/ask", onProgress = _ => ()))
            _ <- arrived.await
            _ <- running.interrupt
            result <- Abort.run[Timeout](Async.timeout(5.seconds)(cancelled.await))
          yield result
    yield assert(result.isSuccess, result.toString)

  "an interrupted command leaves another connection's command with the same request ID running".ignoredOnNativeMac in:
    for
      started <- Latch.init(1)
      queued <- Latch.init(1)
      cancelled <- Latch.init(1)
      running = Run(
        Chunk.empty,
        reply = Right(done),
        arrived = started.release,
        untilCancelled = true,
        onCancel = cancelled.release
      )
      waiting = Run(Chunk.empty, reply = Right(done), hold = 1.minute, arrived = queued.release)
      result <- withSbt(Map("lib/run" -> running, "lib/ask" -> waiting)): workspace =>
        Scope.run:
          for
            _ <- Fiber.init(build(workspace).runCommand("lib/run", onProgress = _ => ()))
            _ <- started.await
            asking <- Fiber.init(build(workspace).runCommand("lib/ask", onProgress = _ => ()))
            _ <- queued.await
            _ <- asking.interrupt
            result <- Abort.run[Timeout](Async.timeout(500.millis)(cancelled.await))
          yield result
    yield assert(result.isFailure, result.toString)

  "files format in one scalafmtOnly run on the project holding one, each path absolute and quoted".ignoredOnNativeMac in:
    val command = "libJS/scalafmtOnly \"/work/notes/A.scala\" \"/work/lib/js/src/say \\\"hi\\\".scala\""
    withSbt(Map(command -> FakeSbtServer.answer(done)), crossSources): workspace =>
      format(workspace, "/work/notes/A.scala", "/work/lib/js/src/say \"hi\".scala").map: result =>
        assert(result == Result.succeed(Formatted(FormatStatus.Finished, Chunk.empty)), result.toString)

  "files only the sbt build holds format with scalafmtOnly on the root project".ignoredOnNativeMac in:
    val held = """{"items":[{"target":{"uri":"file:/work/#root-build"},"sources":[""" +
      """{"uri":"file:///work/build.sbt","kind":1,"generated":false},""" +
      """{"uri":"file:///work/project/","kind":2,"generated":false}]}]}"""
    val answers = Map("bspWorkspaceBuildTargets" -> rootedTargets, rootedSources -> held)
    val command = "root/scalafmtOnly \"/work/build.sbt\" \"/work/project/Deps.scala\""
    withSbt(Map(command -> FakeSbtServer.answer(done)), answers): workspace =>
      format(workspace, "/work/build.sbt", "/work/project/Deps.scala").map: result =>
        assert(result == Result.succeed(Formatted(FormatStatus.Finished, Chunk.empty)), result.toString)

  "a file no module holds fails the format".ignoredOnNativeMac in:
    withSbt(answers = crossSources): workspace =>
      format(workspace, "/work/notes/A.scala").map: result =>
        assert(result == Result.fail(BuildFailure("No module holds /work/notes/A.scala.")), result.toString)

  "the whole workspace formats with scalafmtAll, then scalafmtSbt, on the root project".ignoredOnNativeMac in:
    val run = Run(Chunk(log("Own error")), reply = Left(-32603 -> "(root / scalafmtSbt) boom"))
    withSbt(
      Map("root/scalafmtAll; root/scalafmtSbt" -> run),
      answers = Map("bspWorkspaceBuildTargets" -> rootedTargets)
    ): workspace =>
      Abort
        .run[BuildFailure](build(workspace).formatAll(onProgress = _ => ()))
        .map: result =>
          val expected = Formatted(FormatStatus.Failed("(root / scalafmtSbt) boom"), Chunk("Own error"))
          assert(result == Result.succeed(expected), result.toString)

  "sbt rejecting the scalafmt command means the plugin is missing".ignoredOnNativeMac in:
    val answers = Map(
      "bspWorkspaceBuildTargets" -> rootedTargets,
      rootedSources -> sources("libJS/Compile" -> Chunk("js/src"))
    )
    withSbt(answers = answers): workspace =>
      for
        files <- format(workspace, "/work/lib/js/src/A.scala")
        all <- Abort.run[BuildFailure](build(workspace).formatAll(onProgress = _ => ()))
      yield
        val missing = Result.succeed(Formatted(FormatStatus.PluginMissing, Chunk.empty))
        assert(files == missing && all == missing, s"$files $all")

  "a test run sends BSP's test params, and keeps and passes on every line sbt logs, uncolored".ignoredOnNativeMac in:
    val logs = Chunk(
      "build/logMessage" -> """{"type":4,"message":"running LibTest"}""",
      // sbt colors messages with escape codes.
      "build/logMessage" -> "{\"type\":2,\"message\":\"\\u001b[33mdeprecated\\u001b[0m\"}",
      "build/logMessage" -> """{"type":3,"message":"Passed: Total 1"}"""
    )
    withSbt(Map(testCommand("LibTest", "OtherTest") -> Run(logs, statusReply(statusCode = 1)))): workspace =>
      for
        passed <- AtomicRef.init(Chunk.empty[LogLine])
        result <- Abort.run[BuildFailure](
          build(workspace).test(
            Chunk(ModuleTests(moduleId("lib/Test"), Chunk(ClassName("LibTest"), ClassName("OtherTest")))),
            onLog = line => passed.updateAndGet(_.append(line)).unit
          )
        )
        passedOn <- passed.get
      yield
        val lines = Chunk(
          LogLine(LogLevel.Log, "running LibTest"),
          LogLine(LogLevel.Warning, "deprecated"),
          LogLine(LogLevel.Info, "Passed: Total 1")
        )
        assert(result == Result.succeed(Tested(TestStatus.Passed, lines)) && passedOn == lines, s"$result $passedOn")

  "a test run forgets the lines logged before sbt starts it and after it replies".ignoredOnNativeMac in:
    val run = Run(
      Chunk(log("other"), commandStart, log("own")),
      statusReply(statusCode = 2),
      after = Chunk(commandStart, log("next"))
    )
    withSbt(Map(testCommand("*") -> run)): workspace =>
      Abort
        .run[BuildFailure](
          build(workspace).test(Chunk(ModuleTests(moduleId("lib/Test"), Chunk(ClassName.All))), onLog = _ => ())
        )
        .map: result =>
          val expected = Tested(TestStatus.Failed, Chunk(LogLine(LogLevel.Error, "own")))
          assert(result == Result.succeed(expected), result.toString)

  "a run with failed tests fails, and sbt failing the request rejects it with its message".ignoredOnNativeMac in:
    val rejection = "java.util.NoSuchElementException: key not found"
    for
      failed <- withSbt(Map(testCommand("*") -> Run(Chunk.empty, statusReply(statusCode = 2))))(test(_, "*"))
      rejected <- withSbt(Map(testCommand("*") -> Run(Chunk.empty, Left(-32603 -> rejection))))(test(_, "*"))
    yield assert(
      failed == Result.succeed(TestStatus.Failed) && rejected == Result.succeed(TestStatus.Rejected(rejection)),
      s"$failed $rejected"
    )

  "output paths are the folders sbt answers".ignoredOnNativeMac in:
    val paths = """{"items":[{"target":{"uri":"file:/work/#lib/Test"},""" +
      """"outputPaths":[{"uri":"file:/work/lib/target/","kind":2}]}]}"""
    withSbt(answers = Map("bspBuildTargetOutputPaths file:/work/#lib/Test" -> paths)): workspace =>
      Abort
        .run[BuildFailure](build(workspace).outputPaths(Chunk(moduleId("lib/Test"))))
        .map(result => assert(result == Result.succeed(Chunk(Path("/work/lib/target"))), result.toString))

  "accept gets the listed base folders".ignoredOnNativeMac in:
    withSbt(): workspace =>
      for
        accepted <- AtomicRef.init(Chunk.empty[Path])
        result <- Abort.run[BuildFailure](build(workspace, accept = folders => accepted.set(folders)).modules)
        folders <- accepted.get
      yield
        val expected = Chunk("/work/lib/", "/work/lib/", "/work/libJS/", "/work/web/").map(Path(_))
        assert(result.isSuccess && folders == expected, s"$result $folders")

  "a refused sbt fails the listing".ignoredOnNativeMac in:
    withSbt(): workspace =>
      val refused = BuildFailure("The running sbt serves another folder.")
      Abort
        .run[BuildFailure](build(workspace, accept = _ => Abort.fail(refused)).modules)
        .map(result => assert(result == Result.fail(refused), result.toString))

  "a refused sbt runs no command".ignoredOnNativeMac in:
    for
      arrived <- AtomicBoolean.init
      run = Run(Chunk.empty, reply = Right(done), arrived = arrived.set(true))
      refused = BuildFailure("The running sbt serves another folder.")
      result <- withSbt(Map("clean" -> run)): workspace =>
        Abort.run[BuildFailure](
          build(workspace, accept = _ => Abort.fail(refused)).runCommand("clean", onProgress = _ => ())
        )
      ran <- arrived.get
    yield assert(result == Result.fail(refused) && !ran, s"$result $ran")

  "a running sbt isn't started".ignoredOnNativeMac in:
    withSbt(): workspace =>
      for
        starts <- AtomicInt.init
        result <- Abort.run[BuildFailure](build(workspace, start = starts.incrementAndGet.unit).modules)
        count <- starts.get
      yield assert(result.isSuccess && count == 0, s"$result $count")

  "a stopped sbt is started once, then listed".ignoredOnNativeMac in:
    for
      workspace <- Path.run(Path.tempDir("kometa-sbt"))
      socket = workspace / "sock"
      _ <- FakeSbtServer.serve(socket, served())
      starts <- AtomicInt.init
      result <- Abort.run[BuildFailure](
        build(workspace, start = starts.incrementAndGet.andThen(FakeSbtServer.activeJson(workspace, socket))).modules
      )
      count <- starts.get
    yield assert(result.map(_.size) == Result.succeed(5) && count == 1, s"$result $count")

  "still no sbt after the start-up fails the listing" in:
    for
      workspace <- Path.run(Path.tempDir("kometa-sbt"))
      starts <- AtomicInt.init
      result <- Abort.run[BuildFailure](build(workspace, start = starts.incrementAndGet.unit).modules)
      count <- starts.get
    yield assert(
      result == Result.fail(BuildFailure(s"No sbt server is running in $workspace.")) && count == 1,
      s"$result $count"
    )

  "a socket nobody listens on fails after the start-up" in:
    for
      workspace <- Path.run(Path.tempDir("kometa-sbt"))
      _ <- FakeSbtServer.activeJson(workspace, workspace / "sock")
      result <- Abort.run[BuildFailure](build(workspace).modules)
    yield assert(
      result.failure.exists(_.message.startsWith(s"No sbt server answers at ${workspace / "sock"} for $workspace")),
      result.toString
    )

  "a reload names its own request in bspReload, and sbt's null result is a success".ignoredOnNativeMac in:
    // initialize is kometa-1 and the listing kometa-2.
    withSbt(Map("bspReload kometa-3" -> Run(Chunk.empty, reply = Right("null")))): workspace =>
      Abort.run[BuildFailure](build(workspace).reload).map(result => assert(result.isSuccess, result.toString))

  "a build that fails to load fails the reload with sbt's reply, then each error it published".ignoredOnNativeMac in:
    val published = "build/publishDiagnostics" ->
      ("""{"textDocument":{"uri":"file:///work/build.sbt"},"buildTarget":{"uri":"file:/work/project/#root-build"},""" +
        """"diagnostics":[{"range":{"start":{"line":2,"character":0},"end":{"line":2,"character":3}},""" +
        """"severity":1,"message":"not found: value foo"}],"reset":true}""")
    val run = Run(Chunk(published), reply = Left(-32603 -> "Type error in expression"))
    withSbt(Map("bspReload kometa-3" -> run)): workspace =>
      Abort
        .run[BuildFailure](build(workspace).reload)
        .map: result =>
          val expected = BuildFailure("Type error in expression\n/work/build.sbt:3:1: not found: value foo")
          assert(result == Result.fail(expected), result.toString)

  "a failed reload forgets the diagnostics from before sbt starts it and after it replies".ignoredOnNativeMac in:
    val run = Run(
      Chunk(publish(reset = true, typeMismatch), commandStart),
      reply = Left(-32603 -> "Type error"),
      after = Chunk(commandStart, publish(reset = true, typeMismatch))
    )
    withSbt(Map("bspReload kometa-3" -> run)): workspace =>
      Abort
        .run[BuildFailure](build(workspace).reload)
        .map(result => assert(result == Result.fail(BuildFailure("Type error")), result.toString))

  "a reload with no sbt running starts one and only lists, as the fresh sbt just loaded the build".ignoredOnNativeMac in:
    for
      workspace <- Path.run(Path.tempDir("kometa-sbt"))
      socket = workspace / "sock"
      // No bspReload is served.
      _ <- FakeSbtServer.serve(socket, served())
      starts <- AtomicInt.init
      listed <- AtomicInt.init
      result <- Abort.run[BuildFailure](
        build(
          workspace,
          start = starts.incrementAndGet.andThen(FakeSbtServer.activeJson(workspace, socket)),
          accept = _ => listed.incrementAndGet.unit
        ).reload
      )
      startCount <- starts.get
      listCount <- listed.get
    yield assert(result.isSuccess && startCount == 1 && listCount == 1, s"$result $startCount $listCount")

  "scala sources are every module's but the sbt build's, each with its Scala version".ignoredOnNativeMac in:
    val command = "bspBuildTargetSources file:/work/#lib/Compile file:/work/#lib/Test file:/work/#libJS/Compile " +
      "file:/work/#web/Compile"
    val answer = sources("lib/Compile" -> Chunk("jvm/src"), "libJS/Compile" -> Chunk("js/src"))
    withSbt(answers = Map(command -> answer)): workspace =>
      Abort
        .run[BuildFailure](build(workspace).scalaSources)
        .map: result =>
          def folder(name: String): Chunk[SourceEntry] =
            Chunk(SourceEntry(Path(s"/work/lib/$name"), isDirectory = true, generated = false))
          val expected = Chunk(
            ScalaSources(ModuleId("file:/work/#lib/Compile"), ScalaVersion("3.9.0"), folder("jvm/src")),
            ScalaSources(ModuleId("file:/work/#libJS/Compile"), ScalaVersion("3.9.0"), folder("js/src"))
          )
          assert(result == Result.succeed(expected), result.toString)

  "sources jars are every module's but the sbt build's, each jar once".ignoredOnNativeMac in:
    val command = "bspBuildTargetDependencySources file:/work/#lib/Compile file:/work/#lib/Test " +
      "file:/work/#libJS/Compile file:/work/#web/Compile"
    val catsCore = "/cache/org/typelevel/cats-core_3/2.13.0/cats-core_3-2.13.0-sources.jar"
    val munit = "/cache/org/scalameta/munit_3/1.0.0/munit_3-1.0.0-sources.jar"
    val answer = s"""{"items":[{"target":{"uri":"file:/work/#lib/Compile"},"sources":["file:$catsCore"]},""" +
      s"""{"target":{"uri":"file:/work/#lib/Test"},"sources":["file:$catsCore","file:$munit"]}]}"""
    withSbt(answers = Map(command -> answer)): workspace =>
      Abort
        .run[BuildFailure](build(workspace).sourcesJars)
        .map: result =>
          val expected = Chunk(
            SourcesJar(Path(catsCore), Artifact("cats-core_3"), Present(Version("2.13.0"))),
            SourcesJar(Path(munit), Artifact("munit_3"), Present(Version("1.0.0")))
          )
          assert(result == Result.succeed(expected), result.toString)

  "classpaths are every module's but the sbt build's, in the listing's order".ignoredOnNativeMac in:
    val command = "bspBuildTargetScalacOptions file:/work/#lib/Compile file:/work/#lib/Test " +
      "file:/work/#libJS/Compile file:/work/#web/Compile"
    val catsCore = "/cache/cats-core_3-2.13.0.jar"
    def item(id: String, classFolder: String, classpath: String*): String =
      val uris = classpath.map(entry => s""""file:$entry"""").mkString(",")
      s"""{"target":{"uri":"file:/work/#$id"},"options":[],"classpath":[$uris],"classDirectory":"file:$classFolder"}"""
    // sbt answers in no fixed order; web is left out.
    val answer = Chunk(
      item("lib/Test", "/work/lib/test-classes", "/work/lib/classes", "/work/lib/test-classes", catsCore),
      item("libJS/Compile", "/work/libJS/classes", "/work/libJS/classes"),
      item("lib/Compile", "/work/lib/classes", "/work/lib/classes", catsCore)
    ).mkString("""{"items":[""", ",", "]}")
    withSbt(answers = Map(command -> answer)): workspace =>
      Abort
        .run[BuildFailure](build(workspace).classpaths)
        .map: result =>
          def classpath(module: Module, classFolder: String, entries: String*): ModuleClasspath =
            ModuleClasspath(module, Path(classFolder), Chunk.from(entries).map(Path(_)))
          def module(id: String, name: String, baseName: String, platform: Platform): Module =
            Module(moduleId(id), ModuleName(name), baseName, platform, isSbtBuild = false, id.endsWith("/Test"))
          val lib = module("lib/Compile", "lib", baseName = "lib", Platform.Jvm)
          val libTest = module("lib/Test", "lib-test", baseName = "lib-test", Platform.Jvm)
          val libJs = module("libJS/Compile", "libJS", baseName = "lib", Platform.Js)
          val expected = Chunk(
            classpath(lib, "/work/lib/classes", "/work/lib/classes", catsCore),
            classpath(libTest, "/work/lib/test-classes", "/work/lib/classes", "/work/lib/test-classes", catsCore),
            classpath(libJs, "/work/libJS/classes", "/work/libJS/classes")
          )
          assert(result == Result.succeed(expected), result.toString)

  "over TCP, each connection initializes with the token sbt wrote last".ignoredOnNativeMac in:
    for
      workspace <- Path.run(Path.tempDir("kometa-sbt"))
      _ <- FakeSbtServer.initTcp(workspace, served())
      first <- Abort.run[BuildFailure](build(workspace).modules)
      second <- Abort.run[BuildFailure](build(workspace).modules)
    yield assert(first.isSuccess && second.isSuccess, s"$first $second")

  "a token another client spent is read again".ignoredOnNativeMac in:
    for
      workspace <- Path.run(Path.tempDir("kometa-sbt"))
      _ <- FakeSbtServer.initTcp(workspace, served(), spent = true)
      result <- Abort.run[BuildFailure](build(workspace).modules)
    yield assert(result.isSuccess, result.toString)

  "sbt's address is a local URI's unescaped path or a TCP host and port" in:
    val socket = Address.of("local:///Users/me/my%20sbt/sock")
    val tcp = Address.of("tcp://127.0.0.1:5000")
    val pipe = Address.of("local:sbt-server-1234")
    assert(
      socket == Some(Address.Unix(Path("/Users/me/my sbt/sock"))) &&
        tcp == Some(Address.Tcp("127.0.0.1", 5000)) && pipe.isEmpty,
      s"$socket $tcp $pipe"
    )

  "internalErrorMessage strips kyo's prefix however often it repeats, only at the start, and sbt's colors" in:
    val prefix = "Internal error during internal operation: "
    def stripped(operation: JsonRpcInternalError.Operation, message: String): String =
      SbtServerBuild.internalErrorMessage(JsonRpcInternalError(operation, RuntimeException(message)))
    val other = JsonRpcInternalError.Operation.Other
    assert(
      stripped(JsonRpcInternalError.Operation.DecodeResult, "boom") == "Internal error during result decode: boom"
    )
    assert(stripped(other, "boom") == "boom")
    assert(stripped(other, prefix + prefix + "boom") == "boom")
    assert(stripped(other, s"boom: ${prefix}bang") == s"boom: ${prefix}bang")
    assert(
      stripped(
        other,
        "(Compile / \u001b[31mcompileIncremental\u001b[0m) failed"
      ) == "(Compile / compileIncremental) failed"
    )

  "compile statusCode 1 is Ok, 3 Cancelled, others Error; test statusCode 1 is Passed, 3 Cancelled, others Failed" in:
    val codes = Chunk(1, 3, 0, 2, 99)
    assert(
      codes.map(SbtServerBuild.compileStatus) ==
        Chunk(CompileStatus.Ok, CompileStatus.Cancelled, CompileStatus.Error, CompileStatus.Error, CompileStatus.Error)
    )
    assert(
      codes.map(SbtServerBuild.testStatus) ==
        Chunk(TestStatus.Passed, TestStatus.Cancelled, TestStatus.Failed, TestStatus.Failed, TestStatus.Failed)
    )

  "a failed reload's message lists the published errors of every file, skipping warnings, a non-file URI as it is" in:
    def file(uri: String, diagnostics: (Severity, String)*): FileDiagnostics =
      val placed = diagnostics.map((severity, message) =>
        Diagnostic(Position(LineIndex(0), ColumnIndex(0)), Position(LineIndex(0), ColumnIndex(1)), severity, message)
      )
      FileDiagnostics("file:/work/project/#root-build", FileUri(uri), Chunk.from(placed))
    val published = Chunk(
      file("file:/work/build.sbt", Severity.Warning -> "unused", Severity.Error -> "not found: foo"),
      file("file:/work/project/Deps.scala", Severity.Error -> "not found: bar"),
      file("untitled:build.sbt", Severity.Error -> "not found: baz")
    )
    val message = SbtServerBuild.reloadFailure("Type error in expression", published)
    val expected = """Type error in expression
                     |/work/build.sbt:1:1: not found: foo
                     |/work/project/Deps.scala:1:1: not found: bar
                     |untitled:build.sbt:1:1: not found: baz""".stripMargin
    assert(message == expected, message)

  /** `fragment` is the target URI's, `<project>/<configuration>` or `root-build`. */
  private def moduleId(fragment: String): ModuleId = ModuleId(s"file:/work/#$fragment")

  private def compile(workspace: Path, module: String)(using
      Frame
  ): Result[BuildFailure, (Compiled, Chunk[FileDiagnostics])] < Async =
    Abort.run[BuildFailure](build(workspace).compile(Chunk(moduleId(module)), onProgress = _ => ()))

  private def format(workspace: Path, files: String*)(using Frame): Result[BuildFailure, Formatted] < Async =
    Abort.run[BuildFailure](build(workspace).format(Chunk.from(files.map(Path(_))), onProgress = _ => ()))

  /** sbt's reply to a plain command that finished. */
  private val done = """{"status":"Done","channelName":"network-3","execId":"kometa-2","exitCode":0}"""

  /** The status of a run of `classes` in `lib/Test`. */
  private def test(workspace: Path, classes: String*)(using Frame): Result[BuildFailure, TestStatus] < Async =
    Abort.run[BuildFailure](
      build(workspace)
        .test(Chunk(ModuleTests(moduleId("lib/Test"), Chunk.from(classes.map(ClassName(_))))), onLog = _ => ())
        .map(_.status)
    )

  /** Asks a fresh fake sbt with `crossSources`. */
  private def moduleOf(file: String, platform: Maybe[Platform], commands: Map[String, Run] = Map.empty)(using
      Frame
  ): Result[BuildFailure, Maybe[ModuleId]] < (Async & Scope & Abort[Any]) =
    withSbt(commands, crossSources): workspace =>
      Abort.run[BuildFailure](build(workspace).moduleOf(Path(file), platform).map(_.map(_.id)))

  private def build(
      workspace: Path,
      start: Unit < (Async & Abort[BuildFailure]) = Kyo.unit,
      accept: Chunk[Path] => Unit < (Async & Abort[BuildFailure]) = _ => Kyo.unit
  ): SbtServerBuild =
    SbtServerBuild(workspace, start, accept)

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

  /** What sbt logs to a connection as its command starts. */
  private val commandStart = "build/logMessage" -> """{"type":4,"message":"Processing sbt/exec"}"""

  /** Runs `use` in a workspace whose sbt lists `targets`, runs `commands`, and replies to each of `answers` with its
    * JSON, rejecting other command lines.
    */
  private def withSbt[A](commands: Map[String, Run] = Map.empty, answers: Map[String, String] = Map.empty)(
      use: Path => A < (Async & Abort[Any])
  )(using Frame): A < (Async & Scope & Abort[Any]) =
    for
      workspace <- Path.run(Path.tempDir("kometa-sbt"))
      _ <- FakeSbtServer.init(workspace, served(commands, answers))
      result <- use(workspace)
    yield result

  /** `commands` win over `answers`, which win over the listing of `targets`. */
  private def served(
      commands: Map[String, Run] = Map.empty,
      answers: Map[String, String] = Map.empty
  ): Map[String, Run] =
    (Map("bspWorkspaceBuildTargets" -> targets) ++ answers).map((line, json) => line -> FakeSbtServer.answer(json)) ++
      commands
end SbtServerBuildTest
