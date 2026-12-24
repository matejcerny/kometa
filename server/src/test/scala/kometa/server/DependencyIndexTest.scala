package kometa.server

import kometa.*
import kometa.domain.*
import kometa.server.domain.DependencyMatches
import kyo.*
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
          .use(workspace = Path("/a"), Chunk(jar))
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
      assert(first == DependencyMatches(Chunk.empty, pending = 1), first.toString)
      assert(found == expected, found.toString)

  "only the given jars are searched" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      catsEffect <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      fs2 <- write("fs2/io/IO.scala" -> "package fs2.io\n\nobject IO\n")
      index <- DependencyIndex.init(cache)
      _ <- index.use(workspace = Path("/a"), Chunk(catsEffect, fs2))
      _ <- indexed(index, Chunk(catsEffect, fs2), query = "IO")
      found <- indexed(index, Chunk(fs2), query = "IO")
    yield assert(found.map(_.name.value) == Chunk("fs2.io.IO"), found.toString)

  "the limit counts a definition's copies in several jars once" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jars <- Kyo.fill(2)(write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\nclass IOApp\n"))
      index <- DependencyIndex.init(cache)
      _ <- index.use(workspace = Path("/a"), jars)
      _ <- indexed(index, jars, query = "IO")
      found <- index.search(jars, query = "IO", kinds = Set.empty, limit = 1)
    yield
      val names = found.definitions.map(_.name.value)
      assert(names == Chunk("cats.effect.IO", "cats.effect.IO"), found.toString)

  "a new index reads an unchanged jar from the cache" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\n@deprecated(\"old\", \"1.0\")\nclass IO\n")
      _ <- Scope.run(DependencyIndex.init(cache).map(_.await(jar)))
      // Same size and modified time, so only the cache still knows `IO`.
      stamp <- Path.runReadOnly(jar.path.stat)
      _ <- replace(jar, "cats/effect/IO.scala" -> "package cats.effect\n\n@deprecated(\"old\", \"1.0\")\nclass OI\n")
      _ <- Path.run(jar.path.setLastModified(stamp.lastModifiedMs))
      replaced <- Path.runReadOnly(jar.path.stat)
      found <- DependencyIndex.init(cache).map(_.await(jar))
    yield
      assert(replaced == stamp, s"$stamp $replaced")
      val actual = found.map(definition => (definition.name.value, definition.line, definition.lines))
      val expected = Chunk(("cats.effect.IO", SourceLine(4), LineRange(SourceLine(3), SourceLine(4))))
      assert(actual == expected, found.toString)

  "a changed jar is indexed again, by a new index and by the one that indexed it" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      index <- DependencyIndex.init(cache)
      _ <- index.use(workspace = Path("/a"), Chunk(jar))
      _ <- indexed(index, Chunk(jar), query = "IO")
      _ <- replace(jar, "cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\nclass IOApp\n")
      byNew <- Scope.run(DependencyIndex.init(cache).map(_.await(jar)))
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
      _ <- index.use(workspace = Path("/a"), Chunk(notZip, missing))
      found <- indexed(index, Chunk(notZip, missing), query = "IO")
    yield assert(found.isEmpty, found.toString)

  "`use` indexes the workspace's jars without a search" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      index <- DependencyIndex.init(cache)
      _ <- index.use(workspace = Path("/a"), Chunk(jar))
      files <- cacheFiles(cache)
    yield assert(files.size == 1, files.toString)

  "a jar the workspace stopped using leaves memory" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      parsing <- Meter.initSemaphore(1)
      index <- DependencyIndex.init(cache, parsing)
      _ <- index.use(workspace = Path("/a"), Chunk(jar))
      _ <- indexed(index, Chunk(jar), query = "IO")
      _ <- index.use(workspace = Path("/a"), jars = Chunk.empty)
      found <- pending(index, parsing, jar)
    yield assert(found == 1, found.toString)

  "a jar another workspace still uses stays in memory" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      index <- DependencyIndex.init(cache)
      _ <- index.use(workspace = Path("/a"), Chunk(jar))
      _ <- index.use(workspace = Path("/b"), Chunk(jar))
      _ <- indexed(index, Chunk(jar), query = "IO")
      _ <- index.use(workspace = Path("/a"), jars = Chunk.empty)
      again <- index.search(Chunk(jar), query = "IO", kinds = Set.empty, limit = Search.DefaultLimit)
    yield assert(again.pending == 0, again.toString)

  "awaiting a jar no workspace uses and none keeps gives its definitions, but leaves it out of memory" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      parsing <- Meter.initSemaphore(1)
      index <- DependencyIndex.init(cache, parsing)
      found <- index.await(jar)
      left <- pending(index, parsing, jar)
    yield
      assert(found.map(_.name.value) == Chunk("cats.effect.IO"), found.toString)
      assert(left == 1, left.toString)

  "`keep` waits for a jar's definitions" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\nclass IOApp\n")
      index <- DependencyIndex.init(cache)
      found <- index.keep(jar)
    yield
      val expected = Chunk("cats.effect.IO", "cats.effect.IOApp")
      assert(found.map(_.name.value) == expected, found.toString)

  "a kept jar stays in memory when no workspace uses it" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      index <- DependencyIndex.init(cache)
      _ <- index.keep(jar)
      _ <- index.use(workspace = Path("/a"), jars = Chunk.empty)
      again <- index.search(Chunk(jar), query = "IO", kinds = Set.empty, limit = Search.DefaultLimit)
    yield assert(again.pending == 0, again.toString)

  "keeping more jars than the bound evicts the least recently kept one" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jars <- Kyo.fill(DependencyIndex.keptJars + 1)(
        write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      )
      parsing <- Meter.initSemaphore(1)
      index <- DependencyIndex.init(cache, parsing)
      _ <- Kyo.foreachDiscard(jars.init)(index.keep)
      // Keeping the first jar again makes the second the least recently kept.
      _ <- index.keep(jars.head)
      _ <- index.keep(jars.last)
      first <- pending(index, parsing, jars.head)
      second <- pending(index, parsing, jars(1))
    yield assert(first == 0 && second == 1, s"$first $second")

  "an evicted jar a workspace uses stays in memory" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jars <- Kyo.fill(DependencyIndex.keptJars + 1)(
        write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      )
      parsing <- Meter.initSemaphore(1)
      index <- DependencyIndex.init(cache, parsing)
      _ <- index.use(workspace = Path("/a"), Chunk(jars.head))
      _ <- Kyo.foreachDiscard(jars)(index.keep)
      found <- pending(index, parsing, jars.head)
    yield assert(found == 0, found.toString)

  "keeping an evicted jar again reads its definitions from the cache" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jars <- Kyo.fill(DependencyIndex.keptJars + 1)(
        write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      )
      parsing <- Meter.initSemaphore(1)
      index <- DependencyIndex.init(cache, parsing)
      _ <- Kyo.foreachDiscard(jars)(index.keep)
      // Same size and modified time, so only the cache still knows `IO`.
      stamp <- Path.runReadOnly(jars.head.path.stat)
      _ <- replace(jars.head, "cats/effect/IO.scala" -> "package cats.effect\n\nclass OI\n")
      _ <- Path.run(jars.head.path.setLastModified(stamp.lastModifiedMs))
      replaced <- Path.runReadOnly(jars.head.path.stat)
      evicted <- pending(index, parsing, jars.head)
      found <- index.keep(jars.head)
    yield
      assert(replaced == stamp, s"$stamp $replaced")
      assert(evicted == 1, evicted.toString)
      assert(found.map(_.name.value) == Chunk("cats.effect.IO"), found.toString)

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

  /** Searches until no jar is pending. */
  private def indexed(index: DependencyIndex, jars: Chunk[SourcesJar], query: String)(using
      Frame
  ): Chunk[Definition] < Async =
    index
      .search(jars, query, kinds = Set.empty, limit = Search.DefaultLimit)
      .map: matches =>
        if matches.pending == 0 then matches.definitions
        else Async.sleep(10.millis).andThen(indexed(index, jars, query))

  /** 1 when `jar` isn't in memory, else 0. Holding `parsing`'s only permit stops it from indexing. */
  private def pending(index: DependencyIndex, parsing: Meter, jar: SourcesJar)(using
      Frame
  ): Int < (Async & Abort[Closed]) =
    parsing.run(index.search(Chunk(jar), query = "IO", kinds = Set.empty, limit = Search.DefaultLimit)).map(_.pending)

  /** Waits until `cache` holds a jar's outline. */
  private def cacheFiles(cache: Path)(using Frame): Chunk[Path] < (Async & Abort[FileSystemException]) =
    Path
      .runReadOnly(cache.list)
      .map(_.filter(_.name.exists(_.endsWith(".json"))))
      .map(files => if files.nonEmpty then files else Async.sleep(10.millis).andThen(cacheFiles(cache)))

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
