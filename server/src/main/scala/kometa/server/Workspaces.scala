package kometa.server

import kometa.BuildFailure
import kometa.Compilation
import kometa.ModuleListing
import kometa.Reloading
import kometa.SymbolIndex
import kometa.Testing
import kometa.sbt.ConnectionFailed
import kometa.sbt.SbtServerBuild
import kometa.scala3.Scala3Language
import kyo.*

/** `name` is the folder name, unique among the workspaces. `listing` answers list-modules, `compilation` the compile
  * tool, `testing` the test tool, `reloading` import-build.
  */
final case class Workspace(
    name: String,
    path: Path,
    index: SymbolIndex,
    listing: ModuleListing,
    compilation: Compilation,
    testing: Testing,
    reloading: Reloading
)

/** The workspaces given at launch, in argument order. */
final class Workspaces private (val all: Chunk[Workspace]):

  /** The innermost workspace holding `file`, a real path. */
  def containing(file: Path): Maybe[Workspace] =
    Maybe.fromOption(
      all.filter(workspace => file.parts.startsWith(workspace.path.parts)).maxByOption(_.path.parts.size)
    )

  /** The workspace with this name, or whose folder this path leads to. */
  def find(nameOrPath: String)(using Frame): Maybe[Workspace] < Sync =
    all.find(_.name == nameOrPath) match
      case Some(named) => Present(named)
      case None        =>
        Abort.recover[FileSystemException](_ => Absent)(
          RealPath.of(Path(nameOrPath)).map(real => Maybe.fromOption(all.find(_.path == real)))
        )

  /** The error for names `find` doesn't know. */
  def unknown(namesOrPaths: Chunk[String]): String =
    s"Unknown workspaces: ${namesOrPaths.mkString(", ")}. Known: ${all.map(_.name).mkString(", ")}."

  /** The line every tool description ends with. */
  def listing: String =
    s"Workspaces: ${all.map(workspace => s"${workspace.name} (${workspace.path})").mkString(", ")}."
end Workspaces

object Workspaces:
  /** Starts a workspace's sbt server unless one is running. */
  type Start = Path => Unit < (Async & Abort[ConnectionFailed])

  /** Stops a workspace's sbt server. */
  type Shutdown = Path => Unit < (Async & Abort[ConnectionFailed])

  /** Starts indexing every workspace in the background; sbt starts on a workspace's first build call.
    *
    * When the scope closes, `shutdown` runs in each workspace whose sbt this process used and a Kometa booted, unless
    * another running Kometa still uses it.
    */
  def init(folders: Chunk[Path], start: Start, shutdown: Shutdown)(using Frame): Workspaces < (Async & Scope) =
    for
      _ <- Scope.ensure(Async.foreachDiscard(folders)(leave(_, shutdown)))
      all <- Kyo.foreach(folders): path =>
        for
          // Calls start this workspace's sbt one at a time.
          starting <- Meter.initMutex
          build <- AtomicRef.init(Maybe.empty[BuildSources])
          listings <- AtomicRef.init(Map.empty[Path, Chunk[Path]])
          index <- SymbolIndex.init(path, Chunk(Scala3Language), BuildSources.files(path, build, listings))
          (sbtBuild, reloading) <- sbtServer(path, starting, start, build)
        yield Workspace(path.name.getOrElse(path.toString), path, index, sbtBuild, sbtBuild, sbtBuild, reloading)
    yield Workspaces(all)

  /** sbt on its own socket. The first listing loads the build's sources into the index, as does each reload. */
  private def sbtServer(path: Path, starting: Meter, start: Start, build: AtomicRef[Maybe[BuildSources]])(using
      Frame
  ): (Testing, Reloading) < Sync =
    // Set while loading too, since listing the sources calls `accept` again.
    AtomicBoolean.init.map: loaded =>
      def load: Unit < Async =
        BuildSources
          .refresh(path, sbt.scalaSources, build)
          .map(stored => if stored then Kyo.unit else loaded.set(false))
      // A failed or cancelled load clears `loaded`, so the next listing loads again.
      def retriedOnFailure(program: Unit < (Async & Abort[BuildFailure])): Unit < (Async & Abort[BuildFailure]) =
        Sync.ensure((error: Maybe[Result.Error[Any]]) => if error.isEmpty then Kyo.unit else loaded.set(false))(program)
      lazy val sbt: SbtServerBuild = SbtServerBuild(
        path,
        start = buildFailure(join(path).andThen(starting.run(clientFiles(SbtClients.start(path)(start(path)))))),
        // Joins on every listing, so another Kometa's exit can't stop an sbt this one uses.
        accept = baseFolders =>
          buildFailure(ownSbt(path, baseFolders).andThen(join(path)))
            .andThen(loaded.compareAndSet(false, true))
            .map(first => if first then retriedOnFailure(load) else Kyo.unit)
      )
      val reloading = new Reloading:
        def reload(using Frame): Unit < (Async & Abort[BuildFailure]) =
          retriedOnFailure(loaded.set(true).andThen(sbt.reload).andThen(load))
      (sbt, reloading)

  private def join(path: Path)(using Frame): Unit < (Async & Abort[ConnectionFailed]) =
    clientFiles(SbtClients.join(path))

  /** A copied `project/target/active.json` leads sbt to the original folder's server. */
  private def ownSbt(path: Path, folders: Chunk[Path])(using Frame): Unit < Abort[ConnectionFailed] =
    if folders.isEmpty || folders.exists(_.parts.startsWith(path.parts)) then Kyo.unit
    else
      val other = folders.minBy(_.parts.size)
      val message = s"The running sbt serves $other, not $path. " +
        s"Delete $path/project/target/active.json, which points at it, then run import-build."
      Abort.fail(ConnectionFailed(message))

  /** The start-up meter closes only with the workspaces' scope. */
  private def buildFailure(program: Unit < (Async & Abort[ConnectionFailed | Closed]))(using
      Frame
  ): Unit < (Async & Abort[BuildFailure]) =
    def failed(error: ConnectionFailed | Closed): BuildFailure =
      error match
        case connection: ConnectionFailed => BuildFailure(connection.message)
        case _: Closed                    => BuildFailure("Kometa is shutting down.")
    Abort.recover[ConnectionFailed | Closed](error => Abort.fail(failed(error)))(program)

  private def clientFiles[A, S](update: A < (S & Abort[FileSystemException]))(using
      Frame
  ): A < (S & Abort[ConnectionFailed]) =
    Abort.recover[FileSystemException](error => Abort.fail(ConnectionFailed(error.getMessage)))(update)

  private def leave(path: Path, shutdown: Shutdown)(using Frame): Unit < Async =
    Abort.recover[FileSystemException](error =>
      Log.warn(s"Could not update the sbt client files of $path: ${error.getMessage}")
    ):
      SbtClients.leave(path):
        Log
          .info(s"Stopping sbt in $path")
          .andThen(
            Abort.recover[ConnectionFailed](failed => Log.warn(s"Could not stop sbt in $path: ${failed.message}"))(
              shutdown(path)
            )
          )
end Workspaces
