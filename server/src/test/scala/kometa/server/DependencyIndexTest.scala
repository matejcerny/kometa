package kometa.server

import kometa.*
import kometa.domain.*
import kometa.server.domain.DependenciesUnavailable.Recovery
import kometa.server.domain.{ DependenciesUnavailable, DependencyMatches }
import kyo.*
import kyo.Path.PathStat
import kyo.test.*

class DependencyIndexTest extends Test[Any]:
  "a jar still indexing is pending; once it's indexed, its definitions are found" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      parsing <- Meter.initSemaphore(1)
      index <- DependencyIndex.init(cache, parsing)
      // Holding the only permit keeps the jar indexing.
      first <- parsing.run(
        index
          .index(Chunk(jar))
          .andThen(index.search(Chunk(jar), query = "IO", kinds = Set.empty, limit = Search.DefaultLimit))
      )
      found <- indexed(index, Chunk(jar), query = "IO")
    yield
      val location = Location.Dependency(jar.path, jar.artifact, jar.version, entry = JarEntry("cats/effect/IO.scala"))
      val expected = Chunk(
        Definition(
          DefinitionName("cats.effect.IO"),
          Kind.Class,
          location,
          line = SourceLine(3),
          LineRange(SourceLine(3), SourceLine(3)),
          Signature("class IO")
        )
      )
      assert(first == DependencyMatches.Found(Chunk.empty, pending = 1), first.toString)
      assert(found == expected, found.toString)

  "only the given jars are searched" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      catsEffect <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      fs2 <- write("fs2/io/IO.scala" -> "package fs2.io\n\nobject IO\n")
      index <- DependencyIndex.init(cache)
      _ <- index.index(Chunk(catsEffect, fs2))
      _ <- indexed(index, Chunk(catsEffect, fs2), query = "IO")
      found <- indexed(index, Chunk(fs2), query = "IO")
    yield assert(found.map(_.name.value) == Chunk("fs2.io.IO"), found.toString)

  "the limit counts a definition's copies in several jars once" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jars <- Kyo.fill(2)(write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\nclass IOApp\n"))
      index <- DependencyIndex.init(cache)
      _ <- index.index(jars)
      _ <- indexed(index, jars, query = "IO")
      found <- index.search(jars, query = "IO", kinds = Set.empty, limit = 1)
    yield
      val names = found.definitions.map(_.name.value)
      assert(names == Chunk("cats.effect.IO", "cats.effect.IO"), found.toString)

  "matches ranked alike keep the jars' order, then each jar's outline order" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      first <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IOB\nclass Async\nclass IOA\n")
      second <- write("fs2/IO.scala" -> "package fs2\n\nclass IOC\n")
      index <- DependencyIndex.init(cache)
      _ <- index.index(Chunk(first, second))
      forward <- indexed(index, Chunk(first, second), query = "io")
      backward <- indexed(index, Chunk(second, first), query = "io")
    yield
      assert(forward.map(_.name.value) == Chunk("cats.effect.IOB", "cats.effect.IOA", "fs2.IOC"), forward.toString)
      assert(backward.map(_.name.value) == Chunk("fs2.IOC", "cats.effect.IOB", "cats.effect.IOA"), backward.toString)

  "searching a jar while awaiting it gives its best matches of the kinds asked for" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      source = "package cats.effect\n\nclass IOApp\ntrait IOLocal\nclass IO\nclass Async\n"
      jar <- write("cats/effect/IO.scala" -> source)
      index <- DependencyIndex.init(cache)
      found <- index.awaitSearch(jar, query = "IO", kinds = Set(Kind.Class), limit = 1)
    yield assert(found.map(_.name.value) == Chunk("cats.effect.IO"), found.toString)

  "a second index on the same DB reuses an unchanged jar's index without parsing it" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\n@deprecated(\"old\", \"1.0\")\nclass IO\n")
      _ <- Scope.run(DependencyIndex.init(cache).map(_.await(jar, Set.empty)))
      parsing <- Meter.initSemaphore(1)
      index <- DependencyIndex.init(cache, parsing)
      // Holding the only permit, the second index can't parse the jar.
      found <- parsing.run(index.search(Chunk(jar), query = "IO", kinds = Set.empty, limit = Search.DefaultLimit))
    yield
      val actual = found.definitions.map(definition => (definition.name.value, definition.line, definition.lines))
      val expected = Chunk(("cats.effect.IO", SourceLine(4), LineRange(SourceLine(3), SourceLine(4))))
      assert(actual == expected && found.notes.isEmpty, found.toString)

  "a changed jar is indexed again, by a new index and by the one that indexed it" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      index <- DependencyIndex.init(cache)
      _ <- index.index(Chunk(jar))
      _ <- indexed(index, Chunk(jar), query = "IO")
      _ <- replace(jar, "cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\nclass IOApp\n")
      byNew <- Scope.run(
        DependencyIndex
          .init(cache)
          .map(_.awaitSearch(jar, query = "IO", kinds = Set.empty, limit = Search.DefaultLimit))
      )
      bySame <- indexed(index, Chunk(jar), query = "IO")
    yield
      val expected = Chunk("cats.effect.IO", "cats.effect.IOApp")
      assert(byNew.map(_.name) == expected, byNew.toString)
      assert(bySame.map(_.name) == expected, bySame.toString)

  "a jar that's missing or isn't a zip has no definitions and isn't pending" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      notZip <- write()
      _ <- Path.run(notZip.path.write("not a zip"))
      missing = notZip.copy(path = cache / "missing-sources.jar")
      index <- DependencyIndex.init(cache)
      _ <- index.index(Chunk(notZip, missing))
      found <- indexed(index, Chunk(notZip, missing), query = "IO")
    yield assert(found.isEmpty, found.toString)

  "`index` stores the jars' definitions in the DB without a search, and writes no JSON file" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      index <- DependencyIndex.init(cache)
      _ <- index.index(Chunk(jar))
      store <- IndexStore.init(DependencyIndex.database(cache), DependencyIndex.outlineVersion)
      stamp <- Path.runReadOnly(jar.path.stat)
      _ <- stored(store, jar, stamp)
      files <- Path.runReadOnly(cache.list)
    yield assert(!files.exists(_.name.exists(_.endsWith(".json"))), files.toString)

  "awaiting a search in a jar gives its matches, and later searches read them without indexing it again" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\nclass IOApp\n")
      parsing <- Meter.initSemaphore(1)
      index <- DependencyIndex.init(cache, parsing)
      found <- index.awaitSearch(jar, query = "IO", kinds = Set.empty, limit = Search.DefaultLimit)
      left <- pending(index, parsing, jar)
    yield
      val expected = Chunk("cats.effect.IO", "cats.effect.IOApp")
      assert(found.map(_.name.value) == expected, found.toString)
      assert(left == 0, left.toString)

  "a jar with no Scala or Java files is indexed once, with no definitions" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("README.md" -> "IO\n")
      parsing <- Meter.initSemaphore(1)
      index <- DependencyIndex.init(cache, parsing)
      found <- index.awaitSearch(jar, query = "IO", kinds = Set.empty, limit = Search.DefaultLimit)
      left <- pending(index, parsing, jar)
    yield assert(found.isEmpty && left == 0, s"$found $left")

  "a name lookup reads only the definitions it names, and the types its owner names, awaited or not" in:
    val text =
      """package cats.effect
        |
        |class IO:
        |  def flatMap: Int = 1
        |  def map: Int = 2
        |
        |object IO:
        |  def apply: Int = 3
        |
        |class Resource:
        |  def flatMap: Int = 4
        |
        |object syntax:
        |  def IO: Int = 5
        |""".stripMargin
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> text)
      index <- DependencyIndex.init(cache)
      awaited <- index.awaitNamed(jar, "IO.flatMap")
      found <- index.named(Chunk(jar), "IO.flatMap")
    yield
      val expected = Chunk("class cats.effect.IO", "method cats.effect.IO.flatMap", "object cats.effect.IO")
      val shown = (definitions: Chunk[Definition]) =>
        definitions.map(definition => s"${definition.kind.toString.toLowerCase} ${definition.name}")
      assert(shown(awaited) == expected, awaited.toString)
      assert(shown(found.definitions) == expected && found.notes.isEmpty, found.toString)

  "a type lookup reads only the types of the full names asked, awaited or not" in:
    val text =
      """package cats.effect
        |
        |class IO:
        |  def IO: Int = 1
        |
        |object IO
        |
        |trait Sync
        |
        |class Resource
        |""".stripMargin
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> text)
      index <- DependencyIndex.init(cache)
      names = Set("cats.effect.IO", "cats.effect.Sync", "cats.effect.IO.IO", "IO")
      awaited <- index.awaitTypes(jar, names)
      found <- index.types(Chunk(jar), names)
    yield
      val expected = Chunk("class cats.effect.IO", "object cats.effect.IO", "trait cats.effect.Sync")
      val shown = (definitions: Chunk[Definition]) =>
        definitions.map(definition => s"${definition.kind.toString.toLowerCase} ${definition.name}")
      assert(shown(awaited) == expected, awaited.toString)
      assert(shown(found.definitions) == expected && found.notes.isEmpty, found.toString)

  "with a DB file that isn't a database, every lookup is unavailable, naming the file and saying to delete it" in:
    for
      cache <- UnusableCache.init
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      index <- DependencyIndex.init(cache)
      _ <- index.index(Chunk(jar))
      (matches, awaited) <- lookups(index, jar)
    yield
      val database = DependencyIndex.database(cache)
      val problems = unavailable(matches, awaited)
      assert(problems.size == 7 && problems.distinct.size == 1, s"$matches $awaited")
      assert(problems.forall(_.database == database), problems.toString)
      val message = problems.head.message
      assert(message.contains(database.toString) && message.contains("Delete it"), message)
      assert(!problems.head.reason.contains("SQL:"), message)

  "a DB that can't be queried makes every lookup unavailable" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      index <- DependencyIndex.init(cache)
      _ <- index.await(jar, Set.empty)
      _ <- executeRaw(cache, "DROP TABLE definition")
      (matches, awaited) <- lookups(index, jar)
    yield
      val problems = unavailable(matches, awaited)
      assert(problems.size == 7, s"$matches $awaited")
      assert(problems.forall(_.database == DependencyIndex.database(cache)), problems.toString)

  "a jar whose index can't be stored is unavailable, awaited and in later searches" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      index <- DependencyIndex.init(cache)
      _ <- executeRaw(
        cache,
        "CREATE TRIGGER refused BEFORE INSERT ON definition BEGIN SELECT RAISE(ABORT, 'database or disk is full'); END"
      )
      awaited <- Abort.run(index.awaitSearch(jar, query = "IO", kinds = Set.empty, limit = Search.DefaultLimit))
      later <- index.search(Chunk(jar), query = "IO", kinds = Set.empty, limit = Search.DefaultLimit)
    yield
      val problem = awaited.failure
      assert(problem.exists(_.reason.contains("database or disk is full")), awaited.toString)
      assert(problem.map(DependencyMatches.Unavailable(_)).contains(later), later.toString)

  "a pool acquisition timeout is retryable without rebuilding the database" in:
    val file = Path("dependencies.db")
    val timeout = SqlConnectionAcquireTimeoutException(100.millis)
    for
      running <- DependencyIndex.unavailable(file, timeout, onBusy = Recovery.Retry)
      starting <- DependencyIndex.unavailable(file, timeout, onBusy = Recovery.Restart)
    yield
      assert(running.recovery == Recovery.Retry && running.message.contains("Try again"), running.message)
      assert(starting.recovery == Recovery.Restart && starting.message.contains("Restart Kometa"), starting.message)

  "default clients wait more than five seconds for another client's write lock" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      store <- IndexStore.init(DependencyIndex.database(cache), DependencyIndex.outlineVersion)
      index <- DependencyIndex.init(cache)
      storedJar <- write("first/First.scala" -> "class First\n")
      indexedJar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      stamp <- Path.runReadOnly(storedJar.path.stat)
      start <- Latch.init(1)
      publishing <- Latch.init(1)
      indexing <- Latch.init(1)
      writer <- Fiber.init(
        start.await.andThen(publishing.release).andThen(store.publish(storedJar.path, stamp, Chunk.empty))
      )
      reader <- Fiber.init(
        start.await
          .andThen(indexing.release)
          .andThen(
            index.awaitSearch(indexedJar, query = "IO", kinds = Set.empty, limit = Search.DefaultLimit)
          )
      )
      (writerDone, readerDone) <- withWriteLock(cache):
        for
          _ <- start.release
          _ <- publishing.await
          _ <- indexing.await
          _ <- Async.sleep(6.seconds)
          writerDone <- writer.done
          readerDone <- reader.done
        yield (writerDone, readerDone)
      _ <- writer.get
      found <- reader.get
      has <- store.has(storedJar.path, stamp)
    yield
      assert(!writerDone && !readerDone, s"$writerDone $readerDone")
      assert(has && found.map(_.name.value) == Chunk("cats.effect.IO"), s"$has $found")

  "a write lock timeout keeps other matches and retries the jar on a later search" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      healthy <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      blocked <- write("fs2/IO.scala" -> "package fs2\n\nclass IO\n")
      parsing <- Meter.initSemaphore(1)
      index <- DependencyIndex.init(cache, parsing, busyTimeout = 100.millis)
      _ <- index.await(healthy, entries = Set.empty)
      jars = Chunk(healthy, blocked)
      (timedOut, partial) <- withWriteLock(cache):
        for
          timedOut <- Abort.run(
            index.awaitSearch(blocked, query = "IO", kinds = Set.empty, limit = Search.DefaultLimit)
          )
          partial <- index.search(jars, query = "IO", kinds = Set.empty, limit = Search.DefaultLimit)
        yield (timedOut, partial)
      found <- indexed(index, jars, query = "IO")
    yield
      assert(timedOut.failure.exists(_.recovery == Recovery.Retry), timedOut.toString)
      assert(partial.definitions.map(_.name.value) == Chunk("cats.effect.IO"), partial.toString)
      assert(partial.notes == Chunk("1 jar still indexing."), partial.toString)
      assert(found.map(_.name.value) == Chunk("cats.effect.IO", "fs2.IO"), found.toString)

  "after a write lock timeout, a search can read the jar indexed by another client" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      parsing <- Meter.initSemaphore(1)
      index <- DependencyIndex.init(cache, parsing, busyTimeout = 100.millis)
      timedOut <- withWriteLock(cache)(Abort.run(index.await(jar, entries = Set.empty)))
      _ <- Scope.run(DependencyIndex.init(cache).map(_.await(jar, entries = Set.empty)))
      found <- parsing.run(index.search(Chunk(jar), query = "IO", kinds = Set.empty, limit = Search.DefaultLimit))
    yield
      assert(timedOut.failure.exists(_.recovery == Recovery.Retry), timedOut.toString)
      assert(found.definitions.map(_.name.value) == Chunk("cats.effect.IO") && found.notes.isEmpty, found.toString)

  "the cache folder is $XDG_CACHE_HOME/kometa" in:
    System
      .let(withCacheHome(Present("/cache")))(DependencyIndex.folder)
      .map(folder => assert(folder == Path("/cache", "kometa"), folder.toString))

  "without $XDG_CACHE_HOME, or with it empty or relative, the cache folder is ~/.cache/kometa" in:
    for
      unset <- System.let(withCacheHome(Absent))(DependencyIndex.folder)
      empty <- System.let(withCacheHome(Present("")))(DependencyIndex.folder)
      relative <- System.let(withCacheHome(Present("cache")))(DependencyIndex.folder)
    yield
      val expected = Path.userPaths.home / ".cache" / "kometa"
      assert(unset == expected && empty == expected && relative == expected, s"$unset $empty $relative")

  private def withCacheHome(cacheHome: Maybe[String]): System = TestSystem.withEnv("XDG_CACHE_HOME", cacheHome)

  /** What each lookup of `jar` gives: those that don't wait, then those that do. */
  private def lookups(index: DependencyIndex, jar: SourcesJar)(using
      Frame
  ): (Chunk[DependencyMatches], Chunk[Result[DependenciesUnavailable, Chunk[Definition]]]) < Async =
    val jars = Chunk(jar)
    val names = Set("cats.effect.IO")
    for
      searched <- index.search(jars, query = "IO", kinds = Set.empty, limit = Search.DefaultLimit)
      named <- index.named(jars, "IO")
      types <- index.types(jars, names)
      awaitedSearch <- Abort.run(index.awaitSearch(jar, query = "IO", kinds = Set.empty, limit = 1))
      awaited <- Abort.run(index.await(jar, Set(JarEntry("cats/effect/IO.scala"))))
      awaitedNamed <- Abort.run(index.awaitNamed(jar, "IO"))
      awaitedTypes <- Abort.run(index.awaitTypes(jar, names))
    yield (Chunk(searched, named, types), Chunk(awaitedSearch, awaited, awaitedNamed, awaitedTypes))

  /** The problems that `lookups` reported. */
  private def unavailable(
      matches: Chunk[DependencyMatches],
      awaited: Chunk[Result[DependenciesUnavailable, Chunk[Definition]]]
  ): Chunk[DependenciesUnavailable] =
    matches.collect { case DependencyMatches.Unavailable(problem) => problem } ++
      awaited.flatMap(_.failure.toChunk)

  /** Runs `statement` on `cache`'s DB from a client of its own. */
  private def executeRaw(cache: Path, statement: String)(using Frame): Unit < (Async & Abort[SqlException]) =
    Scope.run:
      SqlClient
        .init(s"sqlite://${DependencyIndex.database(cache)}")
        .map(client => DB.run(client)(DB.executeRaw(statement)).unit)

  private def withWriteLock[A, S](cache: Path)(body: A < S)(using Frame): A < (S & Async & Abort[SqlException]) =
    Scope.run:
      SqlClient
        .init(s"sqlite://${DependencyIndex.database(cache)}")
        .map(client => DB.run(client)(DB.transaction(body)))

  /** Searches until no jar is pending. */
  private def indexed(index: DependencyIndex, jars: Chunk[SourcesJar], query: String)(using
      Frame
  ): Chunk[Definition] < (Async & Abort[DependenciesUnavailable]) =
    index
      .search(jars, query, kinds = Set.empty, limit = Search.DefaultLimit)
      .map:
        case DependencyMatches.Found(definitions, 0) => definitions
        case DependencyMatches.Found(_, _)           => Async.sleep(10.millis).andThen(indexed(index, jars, query))
        case DependencyMatches.Unavailable(problem)  => Abort.fail(problem)

  /** 1 when `jar` isn't indexed, else 0. Holding `parsing`'s only permit stops it from indexing. */
  private def pending(index: DependencyIndex, parsing: Meter, jar: SourcesJar)(using
      Frame
  ): Int < (Async & Abort[Closed | DependenciesUnavailable]) =
    parsing
      .run(index.search(Chunk(jar), query = "IO", kinds = Set.empty, limit = Search.DefaultLimit))
      .map:
        case DependencyMatches.Found(_, pending)    => pending
        case DependencyMatches.Unavailable(problem) => Abort.fail(problem)

  /** Waits until `store` has `jar` at `stamp`. */
  private def stored(store: IndexStore, jar: SourcesJar, stamp: PathStat)(using
      Frame
  ): Unit < (Async & Abort[SqlException]) =
    store
      .has(jar.path, stamp)
      .map(has => if has then Kyo.unit else Async.sleep(10.millis).andThen(stored(store, jar, stamp)))

  /** A temporary sources jar of `cats-effect_3` 3.7.1 holding `entries`, each a name and its text. */
  private def write(entries: (String, String)*)(using Frame): SourcesJar < (Sync & Scope & Abort[FileSystemException]) =
    Path
      .run(Path.temp("kometa", "-sources.jar"))
      .map(path => SourcesJar(path, artifact = Artifact("cats-effect_3"), version = Present(Version("3.7.1"))))
      .map(jar => replace(jar, entries*).andThen(jar))

  /** Overwrites `jar` to hold only `entries`. */
  private def replace(jar: SourcesJar, entries: (String, String)*)(using
      Frame
  ): Unit < (Sync & Abort[FileSystemException]) =
    TestJar.write(jar.path, entries*)
end DependencyIndexTest
