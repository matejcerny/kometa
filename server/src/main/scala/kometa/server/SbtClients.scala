package kometa.server

import kyo.*

/** One file per Kometa process using a workspace's sbt, named by its process ID; marks the sbt Kometa booted. */
private[server] object SbtClients:

  def folder(workspace: Path): Path = stateFolder(workspace) / "sbt"

  /** Records this process as a user of the workspace's sbt; waits while another process runs `leave`'s `stop`. */
  def join(workspace: Path)(using Frame): Unit < (Async & Abort[FileSystemException]) =
    locked(workspace):
      ownFile(workspace).map: file =>
        Path.run((stateFolder(workspace) / ".gitignore").write("*\n").andThen(file.write("")))

  /** Runs `start`. An sbt it boots rewrites `project/target/active.json`, which marks that sbt as Kometa's. */
  def start[A, S](workspace: Path)(start: => A < S)(using Frame): A < (S & Sync & Abort[FileSystemException]) =
    Path
      .runReadOnly(serverStamp(workspace))
      .map: before =>
        // Marks an sbt that booted before `start` failed too.
        Sync.ensure(markBooted(workspace, before))(start)

  /** Deletes this process's file; runs `stop` when it had one, no running process has another, and Kometa booted the
    * running sbt.
    */
  def leave[S](workspace: Path)(stop: => Unit < S)(using Frame): Unit < (Async & Abort[FileSystemException] & S) =
    ownFile(workspace).map: file =>
      // Only this process writes or deletes its own file.
      Path
        .runReadOnly(file.exists)
        .map: joined =>
          if !joined then Kyo.unit
          else
            locked(workspace):
              Path
                .run(file.remove)
                .andThen(noOtherRunning(workspace))
                .map: last =>
                  if !last then Kyo.unit
                  else Path.runReadOnly(bootedByKometa(workspace)).map(booted => if booted then stop else Kyo.unit)

  private def stateFolder(workspace: Path): Path = workspace / ".local" / "state" / "kometa"

  /** Holds the stamp of the sbt Kometa last booted. */
  private def bootedFile(workspace: Path): Path = stateFolder(workspace) / "sbt-booted"

  /** sbt writes `active.json` when its server starts, so its time tells servers apart. */
  private def serverStamp(workspace: Path)(using Frame): Maybe[Long] < PathRead =
    val active = workspace / "project" / "target" / "active.json"
    active.exists.map: exists =>
      if exists then active.stat.map(stat => Present(stat.lastModifiedMs)) else Absent

  private def markBooted(workspace: Path, before: Maybe[Long])(using Frame): Unit < Sync =
    Abort.recover[FileSystemException](error =>
      Log.warn(s"Could not mark the sbt Kometa booted in $workspace: ${error.getMessage}")
    ):
      Path.run:
        serverStamp(workspace).map:
          case Present(after) if !before.contains(after) =>
            bootedFile(workspace).write(after.toString, Path.WriteOptions(createFolders = true))
          case _ => Kyo.unit

  private def bootedByKometa(workspace: Path)(using Frame): Boolean < PathRead =
    val booted = bootedFile(workspace)
    booted.exists.map: marked =>
      if !marked then false
      else booted.read.map(stamp => serverStamp(workspace).map(_.exists(_.toString == stamp)))

  /** Shared by every Kometa process. */
  private def locked[A, S](workspace: Path)(program: => A < (Async & Abort[FileSystemException] & S))(using
      Frame
  ): A < (Async & Abort[FileSystemException] & S) =
    Scope.run(Path.runReadOnly(folder(workspace).lock(Path.LockMode.Exclusive)).andThen(program))

  private def noOtherRunning(workspace: Path)(using Frame): Boolean < (Sync & Abort[FileSystemException]) =
    Path.runReadOnly(folder(workspace).list).map(Kyo.filter(_)(isRunning)).map(_.isEmpty)

  private def ownFile(workspace: Path)(using Frame): Path < Sync =
    Sync.defer(folder(workspace) / Pid.current.toString)

  private def isRunning(file: Path)(using Frame): Boolean < Sync =
    Sync.defer(file.name.exists(_.toIntOption.exists(Pid.isAlive)))
end SbtClients
