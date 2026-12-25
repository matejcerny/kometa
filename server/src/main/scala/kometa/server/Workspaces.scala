package kometa.server

import kometa.domain.{ BuildFailure, ModuleClasspath, ScalaSources, SourcesJar }
import kometa.sbt.SbtServerBuild
import kometa.sbt.domain.ConnectionFailed
import kometa.server.domain.{ SbtStart, Workspace, WorkspaceName }
import kometa.{ CommandRunning, Formatting, Reloading, SymbolIndex, Testing }
import kyo.*

/** The workspaces given at launch, in argument order. */
final class Workspaces private (val all: Chunk[Workspace], calls: AtomicInt):

  /** Runs `call`, which uses a workspace's sbt; the workspaces' scope waits for it to end before stopping sbt. */
  private[server] def calling[A, S](call: A < S)(using Frame): A < (S & Async) =
    // A scope closes after its inner scopes, so the count drops after an interrupted command's cancellation.
    Scope.run(Scope.acquireRelease(calls.incrementAndGet)(_ => calls.decrementAndGet).andThen(call))

  /** The innermost workspace holding `file`, a real path. */
  def containing(file: Path): Maybe[Workspace] =
    Maybe.fromOption(
      all.filter(workspace => file.parts.startsWith(workspace.path.parts)).maxByOption(_.path.parts.size)
    )

  /** The workspace with this name, or whose folder this path leads to. */
  def find(nameOrPath: String)(using Frame): Maybe[Workspace] < Sync =
    all.find(_.name.value == nameOrPath) match
      case Some(named) => Present(named)
      case None        =>
        Abort.recover[FileSystemException](_ => Absent)(
          RealPath.of(Path(nameOrPath)).map(real => Maybe.fromOption(all.find(_.path == real)))
        )

  private[server] def select(nameOrPath: Maybe[String])(using Frame): Either[String, Workspace] < Sync =
    nameOrPath match
      case Present(name) => find(name).map(_.toRight(unknown(Chunk(name))))
      case Absent        =>
        if all.size == 1 then Right(all.head)
        else Left(s"Workspace is required. $listing")

  /** The error for names `find` doesn't know. */
  def unknown(namesOrPaths: Chunk[String]): String =
    s"Unknown workspaces: ${namesOrPaths.mkString(", ")}. Known: ${all.map(_.name).mkString(", ")}."

  def listing: String =
    s"Workspaces: ${all.map(_.name).mkString(", ")}."
end Workspaces

object Workspaces:
  /** Starts a workspace's sbt server unless one is running. */
  type Start = Path => Unit < (Async & Abort[ConnectionFailed])

  /** Stops a workspace's sbt server. */
  type Shutdown = Path => Unit < (Async & Abort[ConnectionFailed])

  /** Starts indexing every workspace in the background; `sbtStart` says when each workspace's sbt starts.
    *
    * Each workspace starts with the sources jars and classpaths its last fetch saved in `cacheFolder`, and the module
    * sources its last load saved. Every fetch and load saves them again, and `dependencies` indexes the jars.
    *
    * When the scope closes, it waits for the calls `calling` runs to end. Then `shutdown` runs in each workspace whose
    * sbt this process used and a Kometa booted, unless another running Kometa still uses it.
    */
  def init(
      folders: Chunk[Path],
      dependencies: DependencyIndex,
      cacheFolder: Path,
      sbtStart: SbtStart,
      start: Start,
      shutdown: Shutdown
  )(using Frame): Workspaces < (Async & Scope) =
    for
      calls <- AtomicInt.init
      _ <- Scope.ensure(ended(calls).andThen(Async.foreachDiscard(folders)(leave(_, shutdown))))
      all <- Kyo.foreach(folders): path =>
        for
          // Calls start this workspace's sbt one at a time.
          starting <- Meter.initMutex
          build <- AtomicRef.init(Maybe.empty[domain.BuildSources])
          listings <- AtomicRef.init(Map.empty[Path, Chunk[Path]])
          index <- SymbolIndex.init(path, BuildSources.files(path, build, listings))
          saved <- SavedJars.read(cacheFolder, path)
          jars <- AtomicRef.init(saved)
          _ <- dependencies.use(path, saved)
          savedClasspaths <- SavedJars.readClasspaths(cacheFolder, path)
          classpaths <- AtomicRef.init(savedClasspaths)
          // Used before they're set, so a search can't index fresh jars a second time.
          fetched = (fresh: Chunk[SourcesJar]) =>
            dependencies.use(path, fresh).andThen(jars.set(fresh)).andThen(SavedJars.write(cacheFolder, path, fresh))
          fetchedClasspaths = (fresh: Chunk[ModuleClasspath]) =>
            classpaths.set(fresh).andThen(SavedJars.writeClasspaths(cacheFolder, path, fresh))
          savedSources <- SavedJars.readSources(cacheFolder, path)
          loadedSources = (fresh: Chunk[ScalaSources]) => SavedJars.writeSources(cacheFolder, path, fresh)
          (sbtBuild, reloading) <- sbtServer(path, starting, start, build, loadedSources, fetched, fetchedClasspaths)
        yield Workspace(
          WorkspaceName(path.name.getOrElse(path.toString)),
          path,
          index,
          sbtBuild,
          sbtBuild,
          sbtBuild,
          reloading,
          sbtBuild,
          sbtBuild,
          jars,
          classpaths,
          build,
          savedSources
        )
      _ <- sbtStart match
        case SbtStart.AtLaunch    => Kyo.foreachDiscard(all)(workspace => Fiber.init(loadAtLaunch(workspace)).unit)
        case SbtStart.OnFirstCall => Kyo.unit
    yield Workspaces(all, calls)

  private def ended(calls: AtomicInt)(using Frame): Unit < Async =
    calls.get.map(running => if running == 0 then Kyo.unit else Async.sleep(10.millis).andThen(ended(calls)))

  /** A listing loads the build and then fetches the classpaths and sources jars. */
  private def loadAtLaunch(workspace: Workspace)(using Frame): Unit < Async =
    Abort.recover[BuildFailure](failure =>
      Log.warn(s"Could not load the build of ${workspace.path} at launch: ${failure.message}")
    )(workspace.listing.modules.unit)

  /** sbt on its own socket. The first listing loads the build's sources into the index, as does each reload; then the
    * classpaths and sources jars are fetched in the background and passed to `fetchedClasspaths` and `fetched`, one
    * fetch at a time. After a failed fetch, the next listing fetches again.
    */
  private def sbtServer(
      path: Path,
      starting: Meter,
      start: Start,
      build: AtomicRef[Maybe[domain.BuildSources]],
      loadedSources: Chunk[ScalaSources] => Unit < Sync,
      fetched: Chunk[SourcesJar] => Unit < Async,
      fetchedClasspaths: Chunk[ModuleClasspath] => Unit < Sync
  )(using Frame): (Testing & CommandRunning & Formatting, Reloading) < (Sync & Scope) =
    // `loaded` is set while loading too, since listing the sources calls `accept` again.
    Kyo
      .zip(AtomicBoolean.init, AtomicBoolean.init)
      .map: (loaded, fetchFailed) =>
        // One slot, so requests made during a fetch run as one more fetch.
        Channel
          .init[Unit](capacity = 1)
          .map: wanted =>
            def load: Unit < Async =
              BuildSources
                .refresh(path, sbt.scalaSources, build, loadedSources)
                .map(stored => if stored then requestJars else loaded.set(false))
            // The channel closes only with the workspaces' scope.
            def requestJars: Unit < Sync =
              Abort.recover[Closed](_ => Kyo.unit)(wanted.offer(()).unit)
            // Flagged only once done, so the fetch's own listings don't fetch again.
            def fetchJars: Unit < Async =
              for
                _ <- fetchFailed.set(false)
                classpathsFetched <- fetchOne("classpaths", sbt.classpaths.map(fetchedClasspaths))
                jarsFetched <- fetchOne("sources jars", sbt.sourcesJars.map(fetched))
              yield fetchFailed.set(!(classpathsFetched && jarsFetched))
            def fetchOne(listed: String, fetch: Unit < (Async & Abort[BuildFailure])): Boolean < Async =
              Abort.recover[BuildFailure](failure =>
                Log.warn(s"Could not list the $listed of $path: ${failure.message}").andThen(false)
              )(fetch.andThen(true))
            def refetchIfFailed: Unit < Sync =
              fetchFailed.compareAndSet(true, false).map(failed => if failed then requestJars else Kyo.unit)
            // In the background, as sbt first downloads the missing jars.
            def fetchRequested: Unit < Async =
              Abort.recover[Closed](_ => Kyo.unit)(Loop.forever(wanted.take.andThen(fetchJars)))
            // A failed or cancelled load clears `loaded`, so the next listing loads again.
            def retriedOnFailure(program: Unit < (Async & Abort[BuildFailure])): Unit < (Async & Abort[BuildFailure]) =
              Sync.ensure((error: Maybe[Result.Error[Any]]) => if error.isEmpty then Kyo.unit else loaded.set(false))(
                program
              )
            lazy val sbt: SbtServerBuild = SbtServerBuild(
              path,
              start = buildFailure(join(path).andThen(starting.run(clientFiles(SbtClients.start(path)(start(path)))))),
              // Joins on every listing, so another Kometa's exit can't stop an sbt this one uses.
              accept = baseFolders =>
                buildFailure(ownSbt(path, baseFolders).andThen(join(path)))
                  .andThen(loaded.compareAndSet(false, true))
                  .map(first => if first then retriedOnFailure(load) else refetchIfFailed)
            )
            val reloading = new Reloading:
              def reload(using Frame): Unit < (Async & Abort[BuildFailure]) =
                retriedOnFailure(loaded.set(true).andThen(sbt.reload).andThen(load))
            // Scoped after `leave`, so it stops before `leave` runs.
            Fiber.init(fetchRequested).andThen((sbt, reloading))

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
