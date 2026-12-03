package kometa.server

import kometa.TestRepository.*
import kyo.*
import kyo.test.*

class MainTest extends Test[Any]:
  private def problems(arguments: String*)(using
      Frame
  ): Result[Any, Chunk[WorkspaceFolder]] < (Async & Abort[UsageError]) =
    Abort.run[BadWorkspaces](Main.workspaces(Chunk.from(arguments)))

  private def real(folder: Path)(using Frame): Path < (Sync & Abort[FileSystemException]) =
    Path.runReadOnly(folder.realPath)

  "without arguments the workspace is the current folder" in:
    for
      workspaces <- Main.workspaces(Chunk.empty)
      current <- Path.cwd.map(real)
    yield assert(workspaces == Chunk(WorkspaceFolder(current, BuildBackend.Bsp)), workspaces.toString)

  "each --workspace adds a workspace, in order" in:
    for
      first <- gitRepository
      second <- gitRepository
      workspaces <- Main.workspaces(Chunk("--workspace", first.toString, "--workspace", second.toString))
      expected <- Kyo.foreach(Chunk(first, second))(real)
    yield assert(workspaces == expected.map(WorkspaceFolder(_, BuildBackend.Bsp)), workspaces.toString)

  "each --direct-workspace adds a workspace that asks sbt without BSP, in order" in:
    for
      first <- gitRepository
      second <- gitRepository
      workspaces <- Main.workspaces(Chunk("--direct-workspace", first.toString, "--workspace", second.toString))
      expected <- Kyo.foreach(Chunk(first, second))(real)
    yield
      val folders =
        Chunk(WorkspaceFolder(expected(0), BuildBackend.SbtServer), WorkspaceFolder(expected(1), BuildBackend.Bsp))
      assert(workspaces == folders, workspaces.toString)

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
      repository <- gitRepository
      result <- problems("--workspace", repository.toString, "--direct-workspace", s"$repository/.")
      workspace <- real(repository)
    yield
      val expected = BadWorkspaces(Chunk(s"$workspace: given more than once"))
      assert(result.failure == Present(expected), result.toString)

  "two folders with the same name are refused" in:
    for
      parent <- Path.run(Path.tempDir("kometa-workspaces"))
      _ <- Kyo.foreach(Chunk("a", "b"))(folder => Path.run((parent / folder / "repo").mkDir))
      _ <- Kyo.foreach(Chunk("a", "b"))(folder => git(parent / folder / "repo", "init", "-q"))
      first <- real(parent / "a" / "repo")
      second <- real(parent / "b" / "repo")
      result <- problems("--workspace", first.toString, "--workspace", second.toString)
    yield
      val expected = BadWorkspaces(Chunk(s"Same folder name: $first, $second"))
      assert(result.failure == Present(expected), result.toString)

  "every problem is reported at once" in:
    for
      repository <- gitRepository
      arguments = Chunk("/no/such/one", "/no/such/two", repository.toString, repository.toString)
      result <- problems(arguments.flatMap(folder => Chunk("--workspace", folder))*)
    yield
      val reported = result.failure.collect { case BadWorkspaces(problems) => problems.size }
      assert(reported == Present(3), result.toString)

  "any other argument is refused" in:
    Kyo
      .foreach(Chunk(Chunk("--verbose"), Chunk("--workspace")))(arguments =>
        Abort.run[UsageError](problems(arguments*))
      )
      .map(results => assert(results.forall(_.isFailure), results.toString))
end MainTest
