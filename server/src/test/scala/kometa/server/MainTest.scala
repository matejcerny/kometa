package kometa.server

import kometa.TestRepository.*
import kometa.server.domain.{ BadWorkspaces, SbtStart, UsageError }
import kyo.*
import kyo.test.*

class MainTest extends Test[Any]:
  private def workspaces(arguments: String*)(using
      Frame
  ): Chunk[Path] < (Async & Abort[UsageError | BadWorkspaces]) =
    launch(arguments*).map((workspaces, _) => workspaces)

  private def launch(arguments: String*)(using
      Frame
  ): (Chunk[Path], SbtStart) < (Async & Abort[UsageError | BadWorkspaces]) =
    Path.cwd.map(current => Main.workspaces(Chunk.from(arguments), current))

  private def problems(arguments: String*)(using
      Frame
  ): Result[Any, Chunk[Path]] < (Async & Abort[UsageError]) =
    Abort.run[BadWorkspaces](workspaces(arguments*))

  private def real(folder: Path)(using Frame): Path < (Sync & Abort[FileSystemException]) =
    Path.runReadOnly(folder.realPath)

  /** A git repository holding the given files, as path and text. */
  private def repository(files: (String, String)*)(using
      Frame
  ): Path < (Async & Scope & Abort[FileSystemException | CommandException | Process.ExitCode]) =
    gitRepository.map(repository =>
      Kyo.foreachDiscard(Chunk.from(files))((file, text) => write(repository, file, text)).andThen(repository)
    )

  private def sbtRepository(using
      Frame
  ): Path < (Async & Scope & Abort[FileSystemException | CommandException | Process.ExitCode]) =
    repository("build.sbt" -> "")

  private def asWorkspaces(folders: Chunk[Path]): Chunk[String] =
    folders.flatMap(folder => Chunk("--workspace", folder.toString))

  "without arguments the workspace is the current folder" in:
    for
      current <- sbtRepository.map(real)
      launch <- Main.workspaces(Chunk.empty, current)
    yield assert(launch == (Chunk(current), SbtStart.AtLaunch), launch.toString)

  "--lazy-sbt-start alone keeps the current folder as the workspace" in:
    for
      current <- sbtRepository.map(real)
      launch <- Main.workspaces(Chunk("--lazy-sbt-start"), current)
    yield assert(launch == (Chunk(current), SbtStart.OnFirstCall), launch.toString)

  "--lazy-sbt-start starts sbt on the first call, before or after --workspace" in:
    for
      first <- sbtRepository
      second <- sbtRepository
      before <- launch("--lazy-sbt-start" +: asWorkspaces(Chunk(first, second))*)
      between <- launch("--workspace", first.toString, "--lazy-sbt-start", "--workspace", second.toString)
      after <- launch(asWorkspaces(Chunk(first, second)) :+ "--lazy-sbt-start"*)
      workspaces <- Kyo.foreach(Chunk(first, second))(real)
    yield
      val expected = (workspaces, SbtStart.OnFirstCall)
      assert(Chunk(before, between, after).forall(_ == expected), s"$before\n$between\n$after")

  "each --workspace without --lazy-sbt-start starts sbt at launch" in:
    for
      repository <- sbtRepository
      (_, sbtStart) <- launch("--workspace", repository.toString)
    yield assert(sbtStart == SbtStart.AtLaunch, sbtStart.toString)

  "without arguments a current folder with no build is refused" in:
    for
      current <- gitRepository.map(real)
      result <- Abort.run[BadWorkspaces](Main.workspaces(Chunk.empty, current))
    yield
      val expected = BadWorkspaces(Chunk(s"No sbt build in $current. Point --workspace at the build root."))
      assert(result.failure == Present(expected), result.toString)

  "each --workspace adds a workspace, in order" in:
    for
      first <- sbtRepository
      second <- sbtRepository
      workspaces <- workspaces("--workspace", first.toString, "--workspace", second.toString)
      expected <- Kyo.foreach(Chunk(first, second))(real)
    yield assert(workspaces == expected, workspaces.toString)

  "an sbt build is found by build.sbt or by sbt.version in project/build.properties" in:
    for
      byBuild <- sbtRepository
      byProperties <- repository("project/build.properties" -> "sbt.log.noformat=true\nsbt.version = 2.1.0\n")
      workspaces <- workspaces(asWorkspaces(Chunk(byBuild, byProperties))*)
      expected <- Kyo.foreach(Chunk(byBuild, byProperties))(real)
    yield assert(workspaces == expected, workspaces.toString)

  "Mill, both tools, and no build at the root are all refused at once" in:
    for
      mill <- Kyo.foreach(Chunk("build.mill", "build.mill.scala", "build.sc"))(file => repository(file -> ""))
      both <- repository("build.sbt" -> "", "build.mill" -> "")
      unversioned <- repository("project/build.properties" -> "sbt.log.noformat=true\n")
      nested <- repository("module/build.sbt" -> "")
      folders = mill ++ Chunk(both, unversioned, nested)
      result <- problems(asWorkspaces(folders)*)
      resolved <- Kyo.foreach(folders)(real)
    yield
      val expected = BadWorkspaces(
        resolved.take(3).map(folder => s"Detected Mill in $folder. Kometa currently supports only sbt.") ++
          Chunk(s"Detected both sbt and Mill in ${resolved(3)}. Kometa can't tell which one to use.") ++
          resolved.drop(4).map(folder => s"No sbt build in $folder. Point --workspace at the build root.")
      )
      assert(result.failure == Present(expected), result.toString)

  "a missing folder is refused" in:
    problems("--workspace", "/no/such/kometa/folder").map: result =>
      val expected = BadWorkspaces(Chunk("/no/such/kometa/folder: no such folder"))
      assert(result.failure == Present(expected), result.toString)

  "a folder behind a locked parent is refused" in:
    for
      parent <- Path.run(Path.tempDir("kometa-locked"))
      locked = parent / "locked"
      folder = locked / "repo"
      _ <- Path.run(folder.mkDir)
      _ <- Scope.acquireRelease(Command("chmod", "000", locked.toString).waitForSuccess)(_ =>
        Abort.run[Process.ExitCode](Command("chmod", "700", locked.toString).waitForSuccess)
      )
      result <- problems("--workspace", folder.toString)
    yield assert(
      result.failure.exists:
        case BadWorkspaces(Chunk(problem)) => problem.startsWith(s"$folder: Permission denied")
        case _                             => false
      ,
      result.toString
    )

  "a folder outside git is refused" in:
    for
      folder <- Path.run(Path.tempDir("kometa-workspace"))
      result <- problems("--workspace", folder.toString)
    yield assert(
      result.failure.exists:
        case BadWorkspaces(Chunk(problem)) => problem.startsWith("git ls-files failed in")
        case _                             => false
      ,
      result.toString
    )

  "the same folder twice is refused" in:
    for
      repository <- sbtRepository
      result <- problems("--workspace", repository.toString, "--workspace", s"$repository/.")
      workspace <- real(repository)
    yield
      val expected = BadWorkspaces(Chunk(s"$workspace: given more than once"))
      assert(result.failure == Present(expected), result.toString)

  "two folders with the same name are refused" in:
    for
      parent <- Path.run(Path.tempDir("kometa-workspaces"))
      _ <- Kyo.foreach(Chunk("a", "b"))(folder => Path.run((parent / folder / "repo").mkDir))
      _ <- Kyo.foreach(Chunk("a", "b"))(folder => git(parent / folder / "repo", "init", "-q"))
      _ <- Kyo.foreach(Chunk("a", "b"))(folder => write(parent / folder / "repo", "build.sbt"))
      first <- real(parent / "a" / "repo")
      second <- real(parent / "b" / "repo")
      result <- problems("--workspace", first.toString, "--workspace", second.toString)
    yield
      val expected = BadWorkspaces(Chunk(s"Same folder name: $first, $second"))
      assert(result.failure == Present(expected), result.toString)

  "every problem is reported at once" in:
    for
      repository <- sbtRepository
      result <- problems(asWorkspaces(Chunk(Path("/no/such/one"), Path("/no/such/two"), repository, repository))*)
    yield
      val reported = result.failure.collect { case BadWorkspaces(problems) => problems.size }
      assert(reported == Present(3), result.toString)

  "any other argument is refused" in:
    Kyo
      .foreach(Chunk(Chunk("--verbose"), Chunk("--workspace"), Chunk("--direct-workspace", "/tmp")))(arguments =>
        Abort.run[UsageError](problems(arguments*))
      )
      .map(results => assert(results.forall(_.isFailure), results.toString))
end MainTest
