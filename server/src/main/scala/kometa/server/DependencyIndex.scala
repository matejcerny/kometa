package kometa.server

import kometa.Search
import kometa.domain.{ Definition, DefinitionName, Kind, LineRange, Location, Signature, SourcesJar }
import kometa.scala3.JarOutliner
import kometa.server.domain.{
  CacheKey,
  CachedDefinition,
  CachedJar,
  DependencyMatches,
  ModifiedMs,
  OutlineVersion,
  SizeBytes
}
import kyo.*
import kyo.Path.PathStat

/** Definitions in dependencies' sources jars. */
trait DependencyIndex:
  /** The best `limit` matches among `jars`, ranked like `Search`, each with its copies in the other jars. Starts
    * indexing the jars not indexed yet, without waiting for them.
    */
  def search(jars: Chunk[SourcesJar], query: String, kinds: Set[Kind], limit: Int)(using
      Frame
  ): DependencyMatches < Async

  /** Every definition indexed so far in `jars`. Starts indexing the others, without waiting for them. */
  def indexed(jars: Chunk[SourcesJar])(using Frame): DependencyMatches < Async

  /** Records `workspace`'s jars and starts indexing the ones not indexed yet, without waiting for them. Drops from
    * memory the jars no workspace uses anymore.
    */
  def use(workspace: Path, jars: Chunk[SourcesJar])(using Frame): Unit < Async
end DependencyIndex

object DependencyIndex:
  /** Name, kind and signature. */
  type CopyKey = (DefinitionName, Kind, Signature)

  /** Copies of one definition in several jars, as in two versions of one artifact, share a key. */
  def copyKey(definition: Definition): CopyKey = (definition.name, definition.kind, definition.signature)

  /** A jar indexed, or indexing, at `stamp`. */
  final private case class Entry(stamp: PathStat, definitions: Fiber.Promise[Chunk[Definition], Any])

  /** `entries` by jar path, and the jar paths each workspace uses. */
  final private case class State(entries: Map[Path, Entry], used: Map[Path, Set[Path]])

  /** Bump when an unchanged jar's outline changes. */
  private val outlineVersion = OutlineVersion(5)

  /** `$XDG_CACHE_HOME/kometa`, by default `~/.cache/kometa`, on every OS. */
  def folder(using Frame): Path < Sync = Xdg.folder("XDG_CACHE_HOME", Path.userPaths.home / ".cache")

  /** Keeps jars' definitions in memory until no workspace uses them, indexing each jar at most once per size and
    * modified time. Caches each jar's outline in a file of its own in `folder`.
    */
  def init(folder: Path)(using Frame): DependencyIndex < (Sync & Scope) =
    for
      state <- AtomicRef.init(State(entries = Map.empty, used = Map.empty))
      processors <- System.availableProcessors
      parsing <- Meter.initSemaphore(processors)
    yield InMemory(folder, state, parsing)

  final private class InMemory(folder: Path, state: AtomicRef[State], parsing: Meter) extends DependencyIndex:
    def search(jars: Chunk[SourcesJar], query: String, kinds: Set[Kind], limit: Int)(using
        Frame
    ): DependencyMatches < Async =
      Kyo
        .foreach(jars)(definitions)
        .map: found =>
          val ranked = Search(found.flatten.flatten, query, kinds, limit = Int.MaxValue)
          val kept = ranked.map(copyKey).distinct.take(limit).toSet
          DependencyMatches(
            ranked.filter(definition => kept.contains(copyKey(definition))),
            pending = found.count(_.isEmpty)
          )

    def indexed(jars: Chunk[SourcesJar])(using Frame): DependencyMatches < Async =
      Kyo.foreach(jars)(definitions).map(found => DependencyMatches(found.flatten.flatten, found.count(_.isEmpty)))

    def use(workspace: Path, jars: Chunk[SourcesJar])(using Frame): Unit < Async =
      state
        .updateAndGet: current =>
          val used = current.used.updated(workspace, jars.map(_.path).toSet)
          val kept = used.values.flatten.toSet
          State(current.entries.filter((path, _) => kept.contains(path)), used)
        .andThen(Kyo.foreachDiscard(jars)(definitions))

    /** Absent while `jar` is indexing. */
    private def definitions(jar: SourcesJar)(using Frame): Maybe[Chunk[Definition]] < Async =
      Abort.recover[FileSystemException](error =>
        Log.warn(s"Could not read ${jar.path}: ${error.getMessage}").andThen(Present(Chunk.empty))
      ):
        for
          stamp <- Path.runReadOnly(jar.path.stat)
          current <- state.get
          found <- entry(current, jar, stamp) match
            case Some(existing) => poll(existing)
            // A cancel between publishing and linking the promise would leave it pending forever.
            case None => Async.uninterruptible(start(jar, stamp))
        yield found

    /** Starts indexing `jar` unless another call started it first. */
    private def start(jar: SourcesJar, stamp: PathStat)(using Frame): Maybe[Chunk[Definition]] < Sync =
      for
        promise <- Fiber.Promise.init[Chunk[Definition], Any]
        previous <- state.getAndUpdate: current =>
          if entry(current, jar, stamp).isDefined then current
          else current.copy(entries = current.entries.updated(jar.path, Entry(stamp, promise)))
        found <- entry(previous, jar, stamp) match
          case Some(existing) => poll(existing)
          case None           =>
            // `parsing` closes with the index's scope, ending the jars still waiting.
            val indexing = Abort.recover[Closed](_ => Chunk.empty[Definition])(parsing.run(index(jar, stamp)))
            Fiber.initUnscoped(indexing).map(promise.becomeDiscard).andThen(Absent)
      yield found

    private def entry(current: State, jar: SourcesJar, stamp: PathStat): Option[Entry] =
      current.entries.get(jar.path).filter(_.stamp == stamp)

    /** Absent while `existing` is indexing. */
    private def poll(existing: Entry)(using Frame): Maybe[Chunk[Definition]] < Sync =
      existing.definitions.poll.map(_.map(_.foldError(_.eval, _ => Chunk.empty)))

    private def index(jar: SourcesJar, stamp: PathStat)(using Frame): Chunk[Definition] < Sync =
      val name = jar.path.name.getOrElse("jar").stripSuffix(".jar")
      // Jars of the same name in other folders get other files.
      val file = folder / s"$name-${jar.path.toString.hashCode.toHexString}.json"
      val key =
        CacheKey(outlineVersion, jar.path.toString, SizeBytes(stamp.sizeBytes), ModifiedMs(stamp.lastModifiedMs))
      cached(file, key).map:
        case Present(cachedJar) =>
          cachedJar.definitions.map: definition =>
            val location = Location.Dependency(jar.path, jar.artifact, jar.version, definition.entry)
            val lines = LineRange(definition.firstLine, definition.lastLine)
            Definition(definition.name, definition.kind, location, definition.line, lines, definition.signature)
        case Absent =>
          Abort.recover[FileSystemException](error =>
            Log.warn(s"Could not index ${jar.path}: ${error.getMessage}").andThen(Chunk.empty)
          ):
            JarOutliner
              .outline(jar.path, jar.artifact, jar.version)
              .map: outlined =>
                Kyo
                  .foreachDiscard(outlined.failures): failure =>
                    Log.warn(s"Could not parse ${failure.entry} in ${jar.path}: ${failure.error.message}")
                  .andThen(store(file, key, outlined.definitions))
                  .andThen(outlined.definitions)
    end index

    /** Absent when `file` is missing, unreadable or for another key. */
    private def cached(file: Path, key: CacheKey)(using Frame): Maybe[CachedJar] < Sync =
      Abort.recover[FileSystemException](_ => Absent)(
        Path.runReadOnly(file.read).map(text => Json.decode[CachedJar](text).toMaybe.filter(_.key == key))
      )

    /** Writes a temporary file first, so readers in other processes never see a partial one. */
    private def store(file: Path, key: CacheKey, definitions: Chunk[Definition])(using Frame): Unit < Sync =
      val cachedDefinitions = definitions.collect:
        case Definition(name, kind, Location.Dependency(_, _, _, entry), line, lines, signature) =>
          CachedDefinition(name, kind, entry, line, lines.first, lines.last, signature)
      Abort.recover[FileSystemException](error => Log.warn(s"Could not write $file: ${error.getMessage}")):
        Random.nextLong.map: random =>
          val temporary = folder / s"${file.name.getOrElse("jar")}.${random.toHexString}.tmp"
          Path.run(
            temporary
              .write(Json.encode(CachedJar(key, cachedDefinitions)))
              .andThen(temporary.move(file, Path.MoveOptions(replace = Path.Replace.Existing)))
          )
  end InMemory
end DependencyIndex
