package kometa

import kyo.*
import kyo.test.*

class GitFilesTest extends Test[Any]:
  "tracked and untracked files are listed, ignored ones are not" in:
    for
      repository <- gitRepository
      _ <- write(repository, ".gitignore", text = "target/\n")
      _ <- write(repository, "src/Tracked.scala")
      _ <- git(repository, "add", "src/Tracked.scala")
      _ <- write(repository, "src/Untracked.scala")
      _ <- write(repository, "src/With space é.scala")
      _ <- write(repository, "target/Generated.scala")
      files <- GitFiles.list(repository)
    yield
      val expected = Set(".gitignore", "src/Tracked.scala", "src/Untracked.scala", "src/With space é.scala")
      assert(files.toSet == expected.map(Path(_)), files.toString)

  "paths are relative to a workspace below the git root" in:
    for
      repository <- gitRepository
      _ <- write(repository, "README.md")
      _ <- write(repository, "build/src/Main.scala")
      files <- GitFiles.list(repository / "build")
    yield assert(files == Chunk(Path("src/Main.scala")), files.toString)

  "a file in a merge conflict is listed once" in:
    val emptyBlob = "e69de29bb2d1d6434b8b29ae775ad8c2e48c5391"
    val stages = Chunk(1, 2, 3).map(stage => s"100644 $emptyBlob $stage\tConflict.scala\n").mkString
    for
      repository <- gitRepository
      _ <- Command("git", "update-index", "--index-info").cwd(repository).stdin(stages).waitForSuccess
      files <- GitFiles.list(repository)
    yield assert(files == Chunk(Path("Conflict.scala")), files.toString)

  "a folder outside git is refused" in:
    for
      folder <- Path.run(Path.tempDir("kometa-no-git"))
      result <- Abort.run[GitFailed](GitFiles.list(folder))
    yield assert(result.failure.exists(_.message.contains("not a git repository")), result.toString)

  private def gitRepository(using
      Frame
  ): Path < (Async & Scope & Abort[FileSystemException | CommandException | Process.ExitCode]) =
    for
      repository <- Path.run(Path.tempDir("kometa-git"))
      _ <- git(repository, "init", "-q")
    yield repository

  private def git(repository: Path, arguments: String*)(using
      Frame
  ): Unit < (Async & Abort[CommandException | Process.ExitCode]) =
    Command(("git" +: arguments)*).cwd(repository).stdin("").waitForSuccess

  private def write(repository: Path, file: String, text: String = "")(using
      Frame
  ): Unit < (Sync & Abort[FileSystemException]) =
    Path.run((repository / file).write(text, Path.WriteOptions(createFolders = true)))
end GitFilesTest
