package kometa.server

import kometa.Search
import kometa.domain.{ Definition, DefinitionName, JarEntry, Kind, Signature, SourcesJar }
import kometa.server.domain.DependenciesUnavailable.Recovery
import kometa.server.domain.{ DependenciesUnavailable, DependencyMatches, OutlineVersion }
import kyo.*
import kyo.Path.PathStat

/** Definitions in dependencies' sources jars. */
trait DependencyIndex:
  /** The best `limit` matches among `jars`, ranked like `Search`, each with its copies in the other jars. Starts
    * indexing the jars not indexed yet, without waiting for them. Unavailable when the DB can't be used, as for every
    * lookup here.
    */
  def search(jars: Chunk[SourcesJar], query: String, kinds: Set[Kind], limit: Int)(using
      Frame
  ): DependencyMatches < Async

  /** Like `search` in `jar` alone, waiting for its index. */
  def awaitSearch(jar: SourcesJar, query: String, kinds: Set[Kind], limit: Int)(using
      Frame
  ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable])

  /** The definitions indexed so far in `jars` that `Lookup.named` may pick for `name`, and the types it may pick for
    * `name`'s owner, in `jars` order. Starts indexing the others, without waiting for them.
    */
  final def named(jars: Chunk[SourcesJar], name: String)(using Frame): DependencyMatches < Async =
    namedAt(jars, name).map(_.matches)

  /** Like `named`, with the stamps of the matching jars. */
  def namedAt(jars: Chunk[SourcesJar], name: String)(using Frame): DependencyIndex.Named < Async

  /** Reads only the index at `stamp`, without starting or waiting for indexing. */
  def definitionsAt(jar: SourcesJar, stamp: PathStat, entries: Set[JarEntry])(using
      Frame
  ): Maybe[Chunk[Definition]] < (Async & Abort[DependenciesUnavailable])

  /** Starts indexing the `jars` not indexed yet, without waiting for them. Does nothing when the DB can't be used. */
  def index(jars: Chunk[SourcesJar])(using Frame): Unit < Async

  /** Waits for `jar`'s definitions in `entries`, indexing it if needed, and reads no others. */
  def await(jar: SourcesJar, entries: Set[JarEntry])(using
      Frame
  ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable])

  /** What `named` finds in `jar`, waiting for its definitions and indexing it if needed. */
  def awaitNamed(jar: SourcesJar, name: String)(using
      Frame
  ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable])

  /** The classes, traits, objects, enums and types indexed so far in `jars` whose full name is one of `fullNames`, in
    * `jars` order. Starts indexing the others, without waiting for them.
    */
  def types(jars: Chunk[SourcesJar], fullNames: Set[String])(using Frame): DependencyMatches < Async

  /** What `types` finds in `jar`, waiting for its definitions and indexing it if needed. */
  def awaitTypes(jar: SourcesJar, fullNames: Set[String])(using
      Frame
  ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable])
end DependencyIndex

object DependencyIndex:
  final case class Named(matches: DependencyMatches, stamps: Map[SourcesJar, PathStat])

  /** Name, kind and signature. */
  type CopyKey = (DefinitionName, Kind, Signature)

  /** Copies of one definition in several jars, as in two versions of one artifact, share a key. */
  def copyKey(definition: Definition): CopyKey = (definition.name, definition.kind, definition.signature)

  /** `found` ranked like `Search`, keeping the best `limit` definitions with all their copies. */
  private[server] def best(found: Chunk[Definition], query: String, kinds: Set[Kind], limit: Int): Chunk[Definition] =
    val ranked = Search(found, query, kinds, limit = Int.MaxValue)
    val kept = ranked.map(copyKey).distinct.take(limit).toSet
    ranked.filter(definition => kept.contains(copyKey(definition)))

  /** How indexing a jar ended. */
  private enum Outcome derives CanEqual:
    /** The store has its index, unless the jar changed meanwhile. */
    case Stored

    /** It couldn't be read, so it has no definitions. */
    case Failed

    /** The DB couldn't check or store its index. */
    case Unstored(problem: DependenciesUnavailable)

  /** A jar's state before reading the store. */
  private enum Status:
    /** It can't be read, so it has no definitions. */
    case Unreadable

    case Indexing(done: Fiber.Promise[Outcome, Any])

    /** The store may have its index at `stamp`. If not, the lookup fails with `problem`, or starts indexing. */
    case Readable(stamp: PathStat, problem: Maybe[DependenciesUnavailable])

  /** Some of a jar's definitions, Absent unless the store has its index at the stamp. */
  private type Read = (SourcesJar, PathStat) => Maybe[Chunk[Definition]] < (Async & Abort[SqlException])

  /** A jar indexing at `stamp`, or failed at `stamp` once `done` completes. */
  final private case class Entry(stamp: PathStat, done: Fiber.Promise[Outcome, Any])

  /** Bump when an unchanged jar's outline changes. */
  private[server] val outlineVersion = OutlineVersion(6)

  /** `$XDG_CACHE_HOME/kometa`, by default `~/.cache/kometa`, on every OS. */
  def folder(using Frame): Path < Sync = Xdg.folder("XDG_CACHE_HOME", Path.userPaths.home / ".cache")

  /** The DB in `folder` holding jars' indexes. */
  private[server] def database(folder: Path): Path = folder / "dependencies.db"

  /** Indexes each jar at most once per size and modified time into `folder`'s DB, which every Kometa process shares.
    * Keeps running jobs and non-retryable failures in memory. Every lookup is unavailable when the DB can't be opened.
    */
  def init(folder: Path)(using Frame): DependencyIndex < (Async & Scope) =
    System.availableProcessors.map(Meter.initSemaphore(_)).map(init(folder, _))

  /** Like `init(folder)`, indexing as many jars at once as `parsing` allows. */
  private[server] def init(folder: Path, parsing: Meter, busyTimeout: Duration = IndexStore.defaultBusyTimeout)(using
      Frame
  ): DependencyIndex < (Async & Scope) =
    val file = database(folder)
    Abort.recover[SqlException | FileSystemException](unavailable(file, _, onBusy = Recovery.Restart).map(Unusable(_))):
      for
        store <- IndexStore.init(file, outlineVersion, busyTimeout)
        entries <- AtomicRef.init(Map.empty[Path, Entry])
      yield Stored(file, store, entries, parsing)

  /** The problem to report for `error` with `file`, logged. */
  private[server] def unavailable(file: Path, error: Exception, onBusy: Recovery)(using
      Frame
  ): DependenciesUnavailable < Sync =
    // Kyo's message goes on with the SQL and connection.
    val reason = error.getMessage.linesIterator.map(_.trim).find(_.nonEmpty).getOrElse(error.getClass.getSimpleName)
    val recovery = error match
      // Kyo maps SQLITE_BUSY and SQLITE_LOCKED to this SQL state.
      case server: SqlServerException if server.sqlState == "55P03" => onBusy
      case _: SqlConnectionAcquireTimeoutException                  => onBusy
      case _                                                        => Recovery.Rebuild
    val problem = DependenciesUnavailable(file, reason, recovery)
    Log.warn(problem.message, error).andThen(problem)

  /** Finds nothing, for `problem`. */
  final private class Unusable(problem: DependenciesUnavailable) extends DependencyIndex:
    def search(jars: Chunk[SourcesJar], query: String, kinds: Set[Kind], limit: Int)(using
        Frame
    ): DependencyMatches < Async =
      DependencyMatches.Unavailable(problem)

    def awaitSearch(jar: SourcesJar, query: String, kinds: Set[Kind], limit: Int)(using
        Frame
    ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable]) =
      Abort.fail(problem)

    def namedAt(jars: Chunk[SourcesJar], name: String)(using Frame): Named < Async =
      Named(DependencyMatches.Unavailable(problem), stamps = Map.empty)

    def definitionsAt(jar: SourcesJar, stamp: PathStat, entries: Set[JarEntry])(using
        Frame
    ): Maybe[Chunk[Definition]] < (Async & Abort[DependenciesUnavailable]) =
      Abort.fail(problem)

    def index(jars: Chunk[SourcesJar])(using Frame): Unit < Async = Kyo.unit

    def await(jar: SourcesJar, entries: Set[JarEntry])(using
        Frame
    ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable]) =
      Abort.fail(problem)

    def awaitNamed(jar: SourcesJar, name: String)(using
        Frame
    ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable]) =
      Abort.fail(problem)

    def types(jars: Chunk[SourcesJar], fullNames: Set[String])(using Frame): DependencyMatches < Async =
      DependencyMatches.Unavailable(problem)

    def awaitTypes(jar: SourcesJar, fullNames: Set[String])(using
        Frame
    ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable]) =
      Abort.fail(problem)
  end Unusable

  /** `entries` by jar path, with `store` in `file`. */
  final private class Stored(file: Path, store: IndexStore, entries: AtomicRef[Map[Path, Entry]], parsing: Meter)
      extends DependencyIndex:
    def search(jars: Chunk[SourcesJar], query: String, kinds: Set[Kind], limit: Int)(using
        Frame
    ): DependencyMatches < Async =
      available:
        Kyo
          .foreach(jars)(status)
          .map: statuses =>
            val readable = jars.zip(statuses).collect { case (jar, status: Status.Readable) => (jar, status) }
            val indexing = statuses.count:
              case Status.Indexing(_) => true
              case _                  => false
            usable(store.search(readable.map((jar, status) => (jar, status.stamp)), query, kinds, limit))
              .map(reads =>
                Kyo.foreach(readable.zip(reads)) { case ((jar, status), read) => stored(jar, status)(read) }
              )
              .map: results =>
                val found = results.collect { case Right(definitions) => definitions }.flatten
                DependencyMatches.Found(best(found, query, kinds, limit), indexing + results.count(_.isLeft))

    def awaitSearch(jar: SourcesJar, query: String, kinds: Set[Kind], limit: Int)(using
        Frame
    ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable]) =
      awaited(jar)((jar, stamp) => store.search(Chunk((jar, stamp)), query, kinds, limit).map(_.headMaybe.flatten))
        .map(best(_, query, kinds, limit))

    def namedAt(jars: Chunk[SourcesJar], name: String)(using Frame): Named < Async =
      Abort.recover[DependenciesUnavailable](problem =>
        Named(DependencyMatches.Unavailable(problem), stamps = Map.empty)
      ):
        Kyo
          .foreach(jars): jar =>
            lookup(jar, failed = Absent): stamp =>
              namedIn(jar, stamp, name).map(_.map(definitions => Present((jar, stamp, definitions))))
          .map: results =>
            val found = results.flatMap(_.getOrElse(Absent).toChunk)
            val matches = DependencyMatches.Found(found.flatMap(_._3), results.count(_.isLeft))
            Named(
              matches,
              found.collect { case (jar, stamp, definitions) if definitions.nonEmpty => jar -> stamp }.toMap
            )

    def definitionsAt(jar: SourcesJar, stamp: PathStat, entries: Set[JarEntry])(using
        Frame
    ): Maybe[Chunk[Definition]] < (Async & Abort[DependenciesUnavailable]) =
      usable(store.definitions(jar, stamp, entries))

    def index(jars: Chunk[SourcesJar])(using Frame): Unit < Async =
      Kyo.foreachDiscard(jars): jar =>
        // Logged when it failed; lookups report it.
        Abort.recover[DependenciesUnavailable](_ => Kyo.unit):
          lookup(jar, failed = ())(stamp => store.has(jar.path, stamp).map(Maybe.when(_)(()))).unit

    def await(jar: SourcesJar, entries: Set[JarEntry])(using
        Frame
    ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable]) =
      awaited(jar)(store.definitions(_, _, entries))

    def awaitNamed(jar: SourcesJar, name: String)(using
        Frame
    ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable]) =
      awaited(jar)(namedIn(_, _, name))

    def types(jars: Chunk[SourcesJar], fullNames: Set[String])(using Frame): DependencyMatches < Async =
      matching(jars)(store.fullNamed(_, _, fullNames, Inspect.inspectedKinds))

    def awaitTypes(jar: SourcesJar, fullNames: Set[String])(using
        Frame
    ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable]) =
      awaited(jar)(store.fullNamed(_, _, fullNames, Inspect.inspectedKinds))

    /** What `read` finds in `jars` indexed so far. Starts indexing the others, without waiting for them. */
    private def matching(jars: Chunk[SourcesJar])(read: Read)(using Frame): DependencyMatches < Async =
      available:
        Kyo
          .foreach(jars)(jar => lookup(jar, failed = Chunk.empty)(read(jar, _)))
          .map(found => DependencyMatches.Found(found.flatMap(_.getOrElse(Chunk.empty)), found.count(_.isLeft)))

    /** What `read` finds in `jar`, waiting for its index. */
    private def awaited(jar: SourcesJar)(read: Read)(using
        Frame
    ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable]) =
      lookup(jar, failed = Chunk.empty)(read(jar, _)).map:
        case Right(found) => found
        case Left(done)   =>
          done.get.map:
            case Outcome.Unstored(problem) => Abort.fail(problem)
            // Looks again, since the jar may have changed while indexing.
            case _ => awaited(jar)(read)

    private def available(found: DependencyMatches < (Async & Abort[DependenciesUnavailable]))(using
        Frame
    ): DependencyMatches < Async =
      Abort.recover[DependenciesUnavailable](DependencyMatches.Unavailable(_))(found)

    private def namedIn(jar: SourcesJar, stamp: PathStat, name: String)(using
        Frame
    ): Maybe[Chunk[Definition]] < (Async & Abort[SqlException]) =
      val owner = name.take(name.lastIndexOf('.').max(0))
      store.named(jar, stamp, name, owner, Inspect.inspectedKinds)

    /** What `read` finds in the store for `jar` at its current stamp, or `failed` when `jar` can't be read. Else Left
      * with the indexing that stores it, started unless running.
      */
    private def lookup[A](jar: SourcesJar, failed: A)(
        read: PathStat => Maybe[A] < (Async & Abort[SqlException])
    )(using Frame): Either[Fiber.Promise[Outcome, Any], A] < (Async & Abort[DependenciesUnavailable]) =
      status(jar).map:
        case Status.Unreadable       => Right(failed)
        case Status.Indexing(done)   => Left(done)
        case status: Status.Readable => usable(read(status.stamp)).map(stored(jar, status))

    /** `jar`'s current stamp and indexing state. */
    private def status(jar: SourcesJar)(using Frame): Status < Async =
      Abort.recover[FileSystemException](error =>
        Log.warn(s"Could not read ${jar.path}: ${error.getMessage}").andThen(Status.Unreadable)
      ):
        Path
          .runReadOnly(jar.path.stat)
          .map: stamp =>
            entries.get
              .map(entry(_, jar, stamp))
              .map:
                case None        => Status.Readable(stamp, problem = Absent)
                case Some(found) =>
                  found.done.done.map: finished =>
                    if !finished then Status.Indexing(found.done)
                    else
                      found.done.get.map:
                        case Outcome.Failed                                                  => Status.Unreadable
                        case Outcome.Unstored(problem) if problem.recovery != Recovery.Retry =>
                          Status.Readable(stamp, Present(problem))
                        case _ => Status.Readable(stamp, problem = Absent)

    /** `found`, read from the store for `jar` at `status`. When Absent, Left with the indexing that stores it, started
      * unless running, or `status.problem`.
      */
    private def stored[A](jar: SourcesJar, status: Status.Readable)(found: Maybe[A])(using
        Frame
    ): Either[Fiber.Promise[Outcome, Any], A] < (Async & Abort[DependenciesUnavailable]) =
      found match
        case Present(found) => Right(found)
        case Absent         =>
          status.problem match
            case Present(problem) => Abort.fail(problem)
            // Cancellation before linking the promise would leave it pending forever.
            case Absent => Async.uninterruptible(start(jar, status.stamp)).map(entry => Left(entry.done))

    /** Starts indexing `jar` unless another call started it first. */
    private def start(jar: SourcesJar, stamp: PathStat)(using Frame): Entry < Sync =
      for
        promise <- Fiber.Promise.init[Outcome, Any]
        started = Entry(stamp, promise)
        previous <- entries.getAndUpdate: current =>
          if entry(current, jar, stamp).isDefined then current else current.updated(jar.path, started)
        found <- entry(previous, jar, stamp) match
          case Some(existing) => Kyo.lift(existing)
          case None           =>
            // `parsing` closes with the index's scope, ending the jars still waiting.
            val indexing = Abort
              .recover[Closed](_ => Outcome.Failed)(parsing.run(outline(jar, stamp)))
              .map: outcome =>
                outcome match
                  case Outcome.Stored | Outcome.Unstored(DependenciesUnavailable(_, _, Recovery.Retry)) =>
                    entries
                      .updateAndGet(current =>
                        if current.get(jar.path).contains(started) then current - jar.path else current
                      )
                      .andThen(outcome)
                  case _ => outcome
            Fiber.initUnscoped(indexing).map(promise.becomeDiscard).andThen(started)
      yield found

    private def entry(current: Map[Path, Entry], jar: SourcesJar, stamp: PathStat): Option[Entry] =
      current.get(jar.path).filter(_.stamp == stamp)

    /** Stores `jar`'s outline at `stamp`, unless the store has it already. */
    private def outline(jar: SourcesJar, stamp: PathStat)(using Frame): Outcome < Async =
      Abort.recover[DependenciesUnavailable](Outcome.Unstored(_)):
        usable(store.has(jar.path, stamp)).map: has =>
          if has then Outcome.Stored
          else
            Abort.recover[FileSystemException](error =>
              Log.warn(s"Could not index ${jar.path}: ${error.getMessage}").andThen(Outcome.Failed)
            ):
              JarOutliner
                .outline(jar.path, jar.artifact, jar.version)
                .map: outlined =>
                  Kyo
                    .foreachDiscard(outlined.failures): failure =>
                      Log.warn(s"Could not parse ${failure.entry} in ${jar.path}: ${failure.error.message}")
                    .andThen(usable(store.publish(jar.path, stamp, outlined.definitions)))
                    .andThen(Outcome.Stored)
    end outline

    /** Fails with the problem to report, since the DB can't be read or written. */
    private def usable[A](run: A < (Async & Abort[SqlException]))(using
        Frame
    ): A < (Async & Abort[DependenciesUnavailable]) =
      Abort.recover[SqlException](unavailable(file, _, onBusy = Recovery.Retry).map(Abort.fail(_)))(run)
  end Stored
end DependencyIndex
