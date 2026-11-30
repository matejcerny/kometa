package kometa.server

import kyo.*

/** One file per Kometa process using a workspace's sbt, named by its process ID. */
private[server] object SbtClients:

  def folder(workspace: Path): Path = stateFolder(workspace) / "sbt"

  /** Records this process as a user of the workspace's sbt; waits while another process runs `leave`'s `stop`. */
  def join(workspace: Path)(using Frame): Unit < (Async & Abort[FileSystemException]) =
    locked(workspace):
      ownFile(workspace).map: file =>
        Path.run((stateFolder(workspace) / ".gitignore").write("*\n").andThen(file.write("")))

  /** Deletes this process's file; runs `stop` when it had one and no running process has another. */
  def leave[S](workspace: Path)(stop: => Unit < S)(using Frame): Unit < (Async & Abort[FileSystemException] & S) =
    ownFile(workspace).map: file =>
      // Only this process writes or deletes its own file.
      Path
        .runReadOnly(file.exists)
        .map: joined =>
          if !joined then Kyo.unit
          else
            locked(workspace):
              Path.run(file.remove).andThen(noOtherRunning(workspace)).map(last => if last then stop else Kyo.unit)

  private def stateFolder(workspace: Path): Path = workspace / ".local" / "state" / "kometa"

  /** Shared by every Kometa process. */
  private def locked[A, S](workspace: Path)(program: => A < (Async & Abort[FileSystemException] & S))(using
      Frame
  ): A < (Async & Abort[FileSystemException] & S) =
    Scope.run(Path.runReadOnly(folder(workspace).lock(Path.LockMode.Exclusive)).andThen(program))

  private def noOtherRunning(workspace: Path)(using Frame): Boolean < (Sync & Abort[FileSystemException]) =
    Path.runReadOnly(folder(workspace).list).map(Kyo.filter(_)(isRunning)).map(_.isEmpty)

  private def ownFile(workspace: Path)(using Frame): Path < Sync =
    Sync.defer(folder(workspace) / ProcessHandle.current().pid().toString)

  private def isRunning(file: Path)(using Frame): Boolean < Sync =
    Sync.defer(file.name.exists(_.toLongOption.exists(pid => ProcessHandle.of(pid).filter(_.isAlive).isPresent)))
end SbtClients
