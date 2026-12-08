package kometa.server

import kometa.BuildFailure
import kometa.CompileStatus
import kometa.Definition
import kometa.GitFailed
import kometa.Kind
import kometa.Location
import kometa.LogLevel
import kometa.LogLine
import kometa.Module
import kometa.ModuleTests
import kometa.Platform
import kometa.TestStatus
import kometa.Tested
import kometa.Testing
import kometa.server.BuildTool.Input
import kometa.server.BuildTool.Request
import kometa.server.BuildTool.Target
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
      BuildTool.request(input) match
        case Left(problem)                               => ToolOutcome.error(problem)
        case Right(Request(Target.File(path), platform)) =>
          BuildTool.withBuildOf(workspaces, path): (workspace, file, progress) =>
            val testing = workspace.testing
            testing
              .moduleOf(file, platform)
              .map:
                case Present(owner) if owner.isTest =>
                  classesIn(workspace, file).map: classes =>
                    testOrFail(testing, progress, classes.map(names => Chunk(ModuleTests(owner.id, names))), input)
                case Present(owner) => ToolOutcome.error(s"$file is in ${owner.name}, not a test module.")
                case Absent         => ToolOutcome.error(BuildTool.noModule(workspace, file, platform))
        case Right(Request(Target.Named(name, module), platform)) =>
          BuildTool.withBuild(workspaces, name): (workspace, progress) =>
            val testing = workspace.testing
            testing.modules.map: modules =>
              val selected = BuildTool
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
              testOrFail(testing, progress, selected.map(everyTest), input)
        case Right(Request(Target.All(name), platform)) =>
          BuildTool.withBuild(workspaces, name): (workspace, progress) =>
            val testing = workspace.testing
            testing.modules.map: modules =>
              val selected = testModules(modules, platform)
              val found = Either.cond(selected.nonEmpty, selected, s"No ${testModulesLabel(platform)}.")
              testOrFail(testing, progress, found.map(everyTest), input)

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
      testing: Testing,
      progress: Progress,
      selected: Either[String, Chunk[ModuleTests]],
      input: Input
  )(using Frame): ToolOutcome < (Async & Abort[BuildFailure]) =
    selected match
      case Left(problem) => ToolOutcome.error(problem)
      case Right(items)  =>
        testing
          .compile(items.map(_.module), progress.update(_))
          .map: (compiled, diagnostics) =>
            if compiled.status != CompileStatus.Ok then
              Compile.reply(compiled, diagnostics, input.limit, input.fullMessages)
            else
              for
                _ <- progress.update(s"Testing ${Compile.counted(items.size, "module")}")
                start <- Clock.now
                tested <- testing.test(items, onLog = line => progress.update(line.message))
                failures <- failedTests(testing, items, tested, start)
                noneRan <- noTestsRan(testing, items, tested, start)
              yield
                if noneRan then ToolOutcome.ok(McpContent.Text("No tests ran"))
                else reply(tested, failures, input.limit, input.fullMessages)

  /** Whether sbt passed a run that wrote no named class's report since `start`; false without a reports folder. */
  private def noTestsRan(testing: Testing, items: Chunk[ModuleTests], tested: Tested, start: Instant)(using
      Frame
  ): Boolean < Async =
    // Only file scope names classes; the other scopes ask for `*`.
    val classes = items.flatMap(_.classes).filter(_ != "*")
    if tested.status != TestStatus.Passed || classes.isEmpty then false
    else
      reportFolders(testing, items).map: folders =>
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
  private def failedTests(testing: Testing, items: Chunk[ModuleTests], tested: Tested, start: Instant)(using
      Frame
  ): Maybe[Chunk[FailedTest]] < Async =
    val classes = classLists(errorLines(tested.log))._1.distinct
    if classes.isEmpty then Absent
    else
      reportFolders(testing, items).map: folders =>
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
  private def reportFolders(testing: Testing, items: Chunk[ModuleTests])(using Frame): Chunk[Path] < Async =
    // The tests already ran; without folders the reply falls back to sbt's log.
    Abort
      .recover[BuildFailure](_ => Chunk.empty[Path])(testing.outputPaths(items.map(_.module)))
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
            case Definition(name, Kind.Class | Kind.Object, Location.Workspace(path), _, _)
                if workspace.path / path == file =>
              name
          .distinct
        Either.cond(classes.nonEmpty, classes, s"$file defines no class or object.")

  private def testModules(modules: Chunk[Module], platform: Maybe[Platform]): Chunk[Module] =
    modules.filter(module => module.isTest && platform.forall(_ == module.platform))

  private def testModulesLabel(platform: Maybe[Platform]): String =
    platform.fold("test modules")(wanted => s"${BuildTool.platformName(wanted)} test modules")

  private def everyTest(modules: Chunk[Module]): Chunk[ModuleTests] =
    modules.map(module => ModuleTests(module.id, Chunk("*")))
end Test
