package kometa

import kyo.*

object TestRepository:
  def gitRepository(using
      Frame
  ): Path < (Async & Scope & Abort[FileSystemException | CommandException | Process.ExitCode]) =
    for
      repository <- Path.run(Path.tempDir("kometa-git"))
      _ <- git(repository, "init", "-q")
    yield repository

  def git(repository: Path, arguments: String*)(using
      Frame
  ): Unit < (Async & Abort[CommandException | Process.ExitCode]) =
    Command(("git" +: arguments)*).cwd(repository).stdin("").waitForSuccess

  def write(repository: Path, file: String, text: String = "")(using
      Frame
  ): Unit < (Sync & Abort[FileSystemException]) =
    Path.run((repository / file).write(text, Path.WriteOptions(createFolders = true)))

  def chmod(repository: Path, target: String, mode: String)(using
      Frame
  ): Unit < (Async & Abort[CommandException | Process.ExitCode]) =
    Command("chmod", mode, target).cwd(repository).stdin("").waitForSuccess
end TestRepository
