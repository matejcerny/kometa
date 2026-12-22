package kometa.server

import kometa.*
import kometa.domain.*
import kometa.server.domain.DependencyMatches
import kyo.*
import kyo.test.*

class DependencyIndexTest extends Test[Any]:
  "the first search starts indexing a jar; once it's indexed, its definitions are found" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      parsing <- Meter.initSemaphore(1)
      index <- DependencyIndex.init(cache, parsing)
      // Holding the only permit keeps the jar indexing.
      first <- parsing.run(index.search(Chunk(jar), query = "IO", kinds = Set.empty, limit = Search.DefaultLimit))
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
      _ <- indexed(index, Chunk(catsEffect, fs2), query = "IO")
      found <- indexed(index, Chunk(fs2), query = "IO")
    yield assert(found.map(_.name.value) == Chunk("fs2.io.IO"), found.toString)

  "the limit counts a definition's copies in several jars once" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jars <- Kyo.fill(2)(write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\nclass IOApp\n"))
      index <- DependencyIndex.init(cache)
      _ <- indexed(index, jars, query = "IO")
      found <- index.search(jars, query = "IO", kinds = Set.empty, limit = 1)
    yield
      val names = found.definitions.map(_.name.value)
      assert(names == Chunk("cats.effect.IO", "cats.effect.IO"), found.toString)

  "a new index reads an unchanged jar from the cache" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\n@deprecated(\"old\", \"1.0\")\nclass IO\n")
      _ <- Scope.run(DependencyIndex.init(cache).map(indexed(_, Chunk(jar), query = "IO")))
      // Same size and modified time, so only the cache still knows `IO`.
      stamp <- Path.runReadOnly(jar.path.stat)
      _ <- replace(jar, "cats/effect/IO.scala" -> "package cats.effect\n\n@deprecated(\"old\", \"1.0\")\nclass OI\n")
      _ <- Path.run(jar.path.setLastModified(stamp.lastModifiedMs))
      replaced <- Path.runReadOnly(jar.path.stat)
      found <- DependencyIndex.init(cache).map(indexed(_, Chunk(jar), query = "IO"))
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
      _ <- indexed(index, Chunk(jar), query = "IO")
      _ <- replace(jar, "cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\nclass IOApp\n")
      byNew <- Scope.run(DependencyIndex.init(cache).map(indexed(_, Chunk(jar), query = "IO")))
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

  "a jar the workspace stopped using leaves memory: searching it again indexes it again" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      index <- DependencyIndex.init(cache)
      _ <- index.use(workspace = Path("/a"), Chunk(jar))
      _ <- indexed(index, Chunk(jar), query = "IO")
      _ <- index.use(workspace = Path("/a"), jars = Chunk.empty)
      // Only indexing again writes the outline back.
      outlines <- cacheFiles(cache)
      _ <- Path.run(Kyo.foreachDiscard(outlines)(_.removeExisting))
      _ <- indexed(index, Chunk(jar), query = "IO")
      files <- Path.runReadOnly(cache.list)
    yield assert(files == outlines, files.toString)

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
