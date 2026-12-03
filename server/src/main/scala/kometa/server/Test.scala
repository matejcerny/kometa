package kometa.server

import kometa.CompileStatus
import kometa.Definition
import kometa.GitFailed
import kometa.Kind
import kometa.Platform
import kometa.bsp.BspClient
import kometa.bsp.LogLevel
import kometa.bsp.LogLine
import kometa.bsp.Module
import kometa.bsp.TestClasses
import kometa.bsp.TestStatus
import kometa.bsp.Tested
import kometa.server.BspTool.Input
import kometa.server.BspTool.Request
import kometa.server.BspTool.Target
import kyo.*
import kyo.McpHandler.ToolOutcome

/** `test`. */
private[server] object Test:
  // sbt 1: `Passed: Total 2, …`; sbt 2: `failed: total 4, …`.
  private val summaryLine = "(?i)(passed|failed|error): total \\d+".r
  // sbt 1: `Failed tests:`; sbt 2: `failed tests:`. The next line lists the classes, one indented per line.
  private val classListHeader = "(?i)(failed tests|error during tests):".r

  def handler(workspaces: Workspaces)(using Frame): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "test",
      description = "Compiles, then runs the tests of a file (scope file), one module (scope module), or every " +
        "module of a workspace (scope all), in test modules only; platform narrows each. Reruns every test, " +
        s"passed before or not. ${Compile.startsSbt}\n${workspaces.listing}",
      annotations = Compile.annotations
    ): input =>
      BspTool.request(input) match
        case Left(problem)                               => ToolOutcome.error(problem)
        case Right(Request(Target.File(path), platform)) =>
          BspTool.withFile(workspaces, path): (workspace, file, client, progress) =>
            BspTool
              .moduleOf(client, workspace, file, platform)
              .map:
                case Right(owner) if owner.isTest =>
                  classesIn(workspace, file).map: classes =>
                    testOrFail(client, progress, classes.map(names => Chunk(TestClasses(owner.id, names))), input)
                case Right(owner)  => ToolOutcome.error(s"$file is in ${owner.name}, not a test module.")
                case Left(problem) => ToolOutcome.error(problem)
        case Right(Request(Target.Named(workspace, module), platform)) =>
          BspTool.withWorkspace(workspaces, workspace): (client, progress) =>
            client.modules.map: modules =>
              val selected = BspTool
                .named(modules, module, platform)
                .flatMap: named =>
                  val names = testModules(modules, platform).map(_.name).sorted
                  val listing = s"${testModulesLabel(platform).capitalize}: " +
                    s"${if names.isEmpty then "none" else names.mkString(", ")}."
                  Either.cond(
                    named.forall(_.isTest),
                    named,
                    s"${named.map(_.name).mkString(", ")} is not a test module. $listing"
                  )
              testOrFail(client, progress, selected.map(everyTest), input)
        case Right(Request(Target.All(workspace), platform)) =>
          BspTool.withWorkspace(workspaces, workspace): (client, progress) =>
            client.modules.map: modules =>
              val selected = testModules(modules, platform)
              val found = Either.cond(selected.nonEmpty, selected, s"No ${testModulesLabel(platform)}.")
              testOrFail(client, progress, found.map(everyTest), input)

  /** The outcome, sbt's message when it failed the request, every summary line sbt logged, then at most `limit`
    * messages: each of `failures`, then the other error lines. Without `failures`, every other error line.
    */
  def reply(tested: Tested, failures: Maybe[Chunk[FailedTest]], limit: Int, fullMessages: Boolean): ToolOutcome =
    val (summaries, others) = tested.log.partition(line => summaryLine.findPrefixOf(line.message).isDefined)
    val errors = errorLines(others)
    val (failed, logged) = failures match
      case Present(tests) =>
        (tests.map(test => s"${test.className} > ${test.name}: ${test.message}"), classLists(errors)._2)
      case Absent => (Chunk.empty, errors)
    val messages = failed ++ logged
    val shown = messages.take(limit)
    def counts(failedCount: Int, loggedCount: Int): Chunk[String] =
      Chunk(failedCount -> "failed test", loggedCount -> "error").collect:
        case (number, noun) if number > 0 => Compile.counted(number, noun)
    val outcome = tested.status match
      case TestStatus.Passed                          => "Tests passed"
      case TestStatus.Failed | TestStatus.Rejected(_) => "Tests failed"
      case TestStatus.Cancelled                       => "Tests cancelled"
    val shownFailed = shown.size.min(failed.size)
    val shownCounts = counts(shownFailed, shown.size - shownFailed)
    val showing =
      if shown.size == messages.size then ""
      else s" (showing ${if shownCounts.isEmpty then "none" else shownCounts.mkString(", ")})"
    val loggedLabel = if logged.isEmpty then "" else " logged"
    val header =
      if messages.isEmpty then outcome
      else s"$outcome: ${counts(failed.size, logged.size).mkString(", ")}$loggedLabel$showing"
    val sbtMessage = tested.status match
      case TestStatus.Rejected(message) => Chunk(message)
      case _                            => Chunk.empty
    val lines = sbtMessage ++ summaries.map(_.message) ++
      shown.map(message => if fullMessages then message else Compile.cut(message))
    ToolOutcome.ok(McpContent.Text((header +: lines).mkString("\n")))
  end reply

  /** Compiles first; a compile that isn't `Ok` answers with the compile reply and runs no tests. */
  private def testOrFail(
      client: BspClient,
      progress: Progress,
      selected: Either[String, Chunk[TestClasses]],
      input: Input
  )(using Frame): ToolOutcome < (Async & Abort[JsonRpcError | Closed]) =
    selected match
      case Left(problem) => ToolOutcome.error(problem)
      case Right(items)  =>
        Compile
          .compile(client, progress.update(_), items.map(_.target))
          .map: (compiled, diagnostics) =>
            if compiled.status != CompileStatus.Ok then
              Compile.reply(compiled, diagnostics, input.limit, input.fullMessages)
            else
              for
                _ <- progress.update(s"Testing ${Compile.counted(items.size, "module")}")
                start <- Clock.now
                tested <- client.test(items, onLog = line => progress.update(line.message))
                failures <- failedTests(client, items, tested, start)
                noneRan <- noTestsRan(client, items, tested, start)
              yield
                if noneRan then ToolOutcome.ok(McpContent.Text("No tests ran"))
                else reply(tested, failures, input.limit, input.fullMessages)

  /** Whether sbt passed a run that wrote no named class's report since `start`; false without a reports folder. */
  private def noTestsRan(client: BspClient, items: Chunk[TestClasses], tested: Tested, start: Instant)(using
      Frame
  ): Boolean < (Async & Abort[Closed]) =
    // Only file scope names classes; the other scopes ask for `*`.
    val classes = items.flatMap(_.classes).filter(_ != "*")
    if tested.status != TestStatus.Passed || classes.isEmpty then false
    else
      reportFolders(client, items).map: folders =>
        Abort.recover[FileSystemException](_ => false):
          Path.runReadOnly:
            // Only sbt's report writer makes the folder; it's missing with JUnitXmlReportPlugin disabled.
            Kyo
              .filter(folders)(_.isDirectory)
              .map: existing =>
                val reports = existing.flatMap(folder => classes.flatMap(JUnitReport.files(folder, _)))
                Kyo
                  .filter(reports)(JUnitReport.writtenSince(_, start))
                  .map(written => existing.nonEmpty && written.isEmpty)
  end noTestsRan

  /** Every failed test in the reports written since `start` of the classes sbt listed; Absent when a listed class has
    * none.
    */
  private def failedTests(client: BspClient, items: Chunk[TestClasses], tested: Tested, start: Instant)(using
      Frame
  ): Maybe[Chunk[FailedTest]] < (Async & Abort[Closed]) =
    val classes = classLists(errorLines(tested.log))._1.distinct
    if classes.isEmpty then Absent
    else
      reportFolders(client, items).map: folders =>
        Abort.recover[FileSystemException](_ => Absent: Maybe[Chunk[FailedTest]]):
          Path.runReadOnly:
            Kyo
              .foreach(classes): className =>
                Kyo.filter(folders.flatMap(JUnitReport.files(_, className)))(JUnitReport.writtenSince(_, start))
              .map(Kyo.foreach(_)(Kyo.foreach(_)(JUnitReport.read)))
              .map: perClass =>
                val found = perClass.map(_.flatten)
                if found.forall(_.nonEmpty) then Present(found.flatten) else Absent
  end failedTests

  /** sbt's default `testReportsDirectory`: `test-reports` in each target's output folder. */
  private def reportFolders(client: BspClient, items: Chunk[TestClasses])(using
      Frame
  ): Chunk[Path] < (Async & Abort[Closed]) =
    // The tests already ran; without folders the reply falls back to sbt's log.
    Abort
      .recover[JsonRpcError](_ => Chunk.empty[Path])(client.outputPaths(items.map(_.target)))
      .map(_.map(_ / "test-reports"))

  /** The class names in sbt's `Failed tests:` and `Error during tests:` lists, and the lines outside the lists. */
  private def classLists(errors: Chunk[String]): (Chunk[String], Chunk[String]) =
    val (classes, others, _) = errors.foldLeft((Chunk.empty[String], Chunk.empty[String], false)):
      case ((classes, others, afterHeader), line) =>
        val lines = Chunk.from(line.linesIterator)
        if classListHeader.matches(line) then (classes, others, true)
        else if afterHeader && lines.forall(_.headOption.exists(_.isWhitespace)) then
          (classes ++ lines.map(_.trim), others, false)
        else (classes, others.append(line), false)
    (classes, others)

  private def errorLines(log: Chunk[LogLine]): Chunk[String] =
    log.filter(_.level == LogLevel.Error).map(_.message)

  /** The classes and objects `file` defines; `testOnly` skips those that aren't tests. */
  private def classesIn(workspace: Workspace, file: Path)(using Frame): Either[String, Chunk[String]] < Async =
    Abort.recover[GitFailed](failed => Left(failed.message)):
      workspace.index.refresh.map: snapshot =>
        val classes = snapshot.definitions
          .collect:
            case Definition(name, Kind.Class | Kind.Object, path, _, _) if workspace.path / path == file => name
          .distinct
        Either.cond(classes.nonEmpty, classes, s"$file defines no class or object.")

  private def testModules(modules: Chunk[Module], platform: Maybe[Platform]): Chunk[Module] =
    modules.filter(module => module.isTest && platform.forall(_ == module.platform))

  private def testModulesLabel(platform: Maybe[Platform]): String =
    platform.fold("test modules")(wanted => s"${BspTool.platformName(wanted)} test modules")

  private def everyTest(modules: Chunk[Module]): Chunk[TestClasses] =
    modules.map(module => TestClasses(module.id, Chunk("*")))
end Test
