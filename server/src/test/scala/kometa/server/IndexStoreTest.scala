package kometa.server

import kometa.domain.*
import kometa.server.domain.OutlineVersion
import kyo.*
import kyo.Path.PathStat
import kyo.test.*

class IndexStoreTest extends Test[Any]:
  "a fresh DB, in a folder not created yet, has no jar indexed" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "cache" / "index.db", version)
      jar <- write("cats/effect/IO.scala" -> "class IO\n")
      stamp <- stat(jar)
      has <- store.has(jar.path, stamp)
      found <- store.matching(jar, stamp, query = "", kinds = Set.empty)
    yield assert(!has && found == Absent, s"$has $found")

  "a published jar's definitions read back in outline order, from another client too" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      jar <- write("cats/effect/IO.scala" -> "class IO\n")
      stamp <- stat(jar)
      definitions = outline(jar, names = "cats.effect.IO", "cats.effect.IOApp", "cats.effect.Async")
      first <- IndexStore.init(folder / "index.db", version)
      _ <- first.publish(jar.path, stamp, definitions)
      second <- IndexStore.init(folder / "index.db", version)
      byFirst <- first.matching(jar, stamp, query = "", kinds = Set.empty)
      bySecond <- second.matching(jar, stamp, query = "", kinds = Set.empty)
    yield assert(byFirst == Present(definitions) && bySecond == Present(definitions), s"$byFirst $bySecond")

  "a search filters by kind and matches substrings only in simple names" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write("cats/effect/IO.scala" -> "class IO\n")
      stamp <- stat(jar)
      classes = outline(jar, names = "cats.effect.IO", "cats.io.Other", "cats.effect.IOApp", "cats.effect.MyIO")
      definitions = classes.map(definition =>
        if definition.name.value.endsWith("IOApp") then definition.copy(kind = Kind.Trait) else definition
      )
      _ <- store.publish(jar.path, stamp, definitions)
      anyKind <- store.matching(jar, stamp, query = "io", kinds = Set.empty)
      traits <- store.matching(jar, stamp, query = "IO", kinds = Set(Kind.Trait))
    yield
      assert(
        anyKind.map(_.map(_.name.value)) == Present(Chunk("cats.effect.IO", "cats.effect.IOApp", "cats.effect.MyIO")),
        s"$anyKind"
      )
      assert(traits.map(_.map(_.name.value)) == Present(Chunk("cats.effect.IOApp")), s"$traits")

  "a search matches Unicode substrings and full-name prefixes ignoring case" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write("café/Été.scala" -> "class Été\n")
      stamp <- stat(jar)
      definitions = outline(jar, names = "Café.Été", "Café.Résumé")
      _ <- store.publish(jar.path, stamp, definitions)
      substring <- store.matching(jar, stamp, query = "TÉ", kinds = Set.empty)
      prefix <- store.matching(jar, stamp, query = "CAFÉ.É", kinds = Set.empty)
    yield
      val expected = Present(definitions.take(1))
      assert(substring == expected, substring.toString)
      assert(prefix == expected, prefix.toString)

  "a search in a jar not indexed at its stamp finds nothing" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write("cats/effect/IO.scala" -> "class IO\n")
      before <- stat(jar)
      _ <- store.publish(jar.path, before, outline(jar, names = "cats.effect.IO"))
      _ <- TestJar.write(jar.path, "cats/effect/IO.scala" -> "class IO\nclass IOApp\n")
      after <- stat(jar)
      found <- store.matching(jar, after, query = "IO", kinds = Set.empty)
    yield assert(before != after && found == Absent, s"$before $after $found")

  "a jar with no definitions is indexed once published" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write()
      stamp <- stat(jar)
      _ <- store.publish(jar.path, stamp, Chunk.empty)
      has <- store.has(jar.path, stamp)
      found <- store.matching(jar, stamp, query = "", kinds = Set.empty)
    yield assert(has && found == Present(Chunk.empty), s"$has $found")

  "a jar changed since it was published isn't indexed until it's published again" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write("cats/effect/IO.scala" -> "class IO\n")
      before <- stat(jar)
      _ <- store.publish(jar.path, before, outline(jar, names = "cats.effect.IO"))
      _ <- TestJar.write(jar.path, "cats/effect/IO.scala" -> "class IO\nclass IOApp\n")
      after <- stat(jar)
      stale <- store.matching(jar, after, query = "", kinds = Set.empty)
      changed = outline(jar, names = "cats.effect.IO", "cats.effect.IOApp")
      _ <- store.publish(jar.path, after, changed)
      found <- store.matching(jar, after, query = "", kinds = Set.empty)
      old <- store.has(jar.path, before)
    yield
      assert(before != after, s"$before $after")
      assert(stale == Absent, stale.toString)
      assert(found == Present(changed), found.toString)
      assert(!old, old.toString)

  "a jar published at another outline version isn't indexed" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      jar <- write("cats/effect/IO.scala" -> "class IO\n")
      stamp <- stat(jar)
      older <- IndexStore.init(folder / "index.db", OutlineVersion(1))
      _ <- older.publish(jar.path, stamp, outline(jar, names = "cats.effect.IO"))
      newer <- IndexStore.init(folder / "index.db", OutlineVersion(2))
      has <- newer.has(jar.path, stamp)
    yield assert(!has, has.toString)

  "publishing a jar indexed at the same stamp keeps the first index" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write("cats/effect/IO.scala" -> "class IO\n")
      stamp <- stat(jar)
      first = outline(jar, names = "cats.effect.IO")
      _ <- store.publish(jar.path, stamp, first)
      _ <- store.publish(jar.path, stamp, outline(jar, names = "cats.effect.OI"))
      found <- store.matching(jar, stamp, query = "", kinds = Set.empty)
    yield assert(found == Present(first), found.toString)

  "an outline of an older jar published after a newer one's doesn't replace it" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write("cats/effect/IO.scala" -> "class IO\n")
      older <- stat(jar)
      _ <- TestJar.write(jar.path, "cats/effect/IO.scala" -> "class IO\nclass IOApp\n")
      newer <- stat(jar)
      changed = outline(jar, names = "cats.effect.IO", "cats.effect.IOApp")
      _ <- store.publish(jar.path, newer, changed)
      _ <- store.publish(jar.path, older, outline(jar, names = "cats.effect.IO"))
      found <- store.matching(jar, newer, query = "", kinds = Set.empty)
      stale <- store.has(jar.path, older)
    yield
      assert(older != newer, s"$older $newer")
      assert(found == Present(changed), found.toString)
      assert(!stale, stale.toString)

  "two clients publishing one jar at once store it once" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      first <- IndexStore.init(folder / "index.db", version)
      second <- IndexStore.init(folder / "index.db", version)
      jar <- write("cats/effect/IO.scala" -> "class IO\n")
      stamp <- stat(jar)
      definitions = outline(jar, names = "cats.effect.IO", "cats.effect.IOApp")
      _ <- Async.zip(first.publish(jar.path, stamp, definitions), second.publish(jar.path, stamp, definitions))
      found <- first.matching(jar, stamp, query = "", kinds = Set.empty)
    yield assert(found == Present(definitions), found.toString)

  "a client publishing while another publishes a big jar waits for it instead of timing out" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      first <- IndexStore.init(folder / "index.db", version)
      second <- IndexStore.init(folder / "index.db", version)
      big <- write("big/Big.scala" -> "class Big\n")
      small <- write("cats/effect/IO.scala" -> "class IO\n")
      bigStamp <- stat(big)
      smallStamp <- stat(small)
      bigDefinitions = outline(big, names = bigNames*)
      smallDefinitions = outline(small, names = "cats.effect.IO")
      // The pause lets the big publish take the write lock first.
      _ <- Async.zip(
        first.publish(big.path, bigStamp, bigDefinitions),
        Async.sleep(50.millis).andThen(second.publish(small.path, smallStamp, smallDefinitions))
      )
      bigFound <- second.matching(big, bigStamp, query = "", kinds = Set.empty)
      smallFound <- first.matching(small, smallStamp, query = "", kinds = Set.empty)
    yield
      assert(bigFound == Present(bigDefinitions), bigFound.map(_.size).toString)
      assert(smallFound == Present(smallDefinitions), smallFound.toString)

  "a client publishing several big jars at once waits for each instead of timing out" in:
    // Slow Kyo's pool timer without changing SQLite's lock timeout.
    Clock.withTimeShift(factor = 0.01):
      for
        folder <- Path.run(Path.tempDir("kometa-store"))
        store <- IndexStore.init(folder / "index.db", version, busyTimeout = 200.millis)
        jars <- Kyo.fill(4)(write("big/Big.scala" -> "class Big\n"))
        stamps <- Kyo.foreach(jars)(stat)
        definitions = jars.map(outline(_, names = bigNames*))
        _ <- Async.foreachDiscard(jars.indices, concurrency = jars.size): index =>
          store.publish(jars(index).path, stamps(index), definitions(index))
        found <- Kyo.foreach(jars.indices)(index =>
          store.matching(jars(index), stamps(index), query = "", kinds = Set.empty)
        )
      yield assert(found == definitions.map(Present(_)), found.map(_.map(_.size)).toString)

  "a client reading a jar another one is publishing sees all of its definitions or none" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      writer <- IndexStore.init(folder / "index.db", version)
      reader <- IndexStore.init(folder / "index.db", version)
      jar <- write("big/Big.scala" -> "class Big\n")
      stamp <- stat(jar)
      definitions = outline(jar, names = bigNames*)
      (_, found) <- Async.zip(writer.publish(jar.path, stamp, definitions), published(reader, jar, stamp))
    yield assert(found == definitions, found.size.toString)

  "reading some entries gives only their definitions, in outline order" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write("cats/effect/IO.scala" -> "class IO\n")
      stamp <- stat(jar)
      definitions = outline(jar, names = "cats.effect.IO", "cats.effect.IOApp", "cats.effect.Async")
      _ <- store.publish(jar.path, stamp, definitions)
      some <- store.definitions(jar, stamp, Set(JarEntry("cats/effect/Async.scala"), JarEntry("cats/effect/IO.scala")))
      none <- store.definitions(jar, stamp, Set(JarEntry("cats/effect/Other.scala")))
      before <- stat(jar)
      _ <- TestJar.write(jar.path, "cats/effect/IO.scala" -> "class IO\nclass IOApp\n")
      after <- stat(jar)
      stale <- store.definitions(jar, after, Set(JarEntry("cats/effect/IO.scala")))
    yield assert(
      some == Present(Chunk(definitions(0), definitions(2))) && none == Present(Chunk.empty) &&
        before != after && stale == Absent,
      s"$some $none $stale"
    )

  private val version = OutlineVersion(1)

  private val bigNames = (1 to 100_000).map(number => s"big.Big$number")

  /** `jar`'s definitions once `store` has them. */
  private def published(store: IndexStore, jar: SourcesJar, stamp: PathStat)(using
      Frame
  ): Chunk[Definition] < (Async & Abort[SqlException]) =
    store
      .matching(jar, stamp, query = "", kinds = Set.empty)
      .map:
        case Present(found) => found
        case Absent         => Async.sleep(1.millis).andThen(published(store, jar, stamp))

  /** A temporary sources jar of `cats-effect_3` 3.7.1 holding `entries`, each a name and its text. */
  private def write(entries: (String, String)*)(using Frame): SourcesJar < (Sync & Scope & Abort[FileSystemException]) =
    Path
      .run(Path.temp("kometa", "-sources.jar"))
      .map(path => SourcesJar(path, artifact = Artifact("cats-effect_3"), version = Present(Version("3.7.1"))))
      .map(jar => TestJar.write(jar.path, entries*).andThen(jar))

  private def stat(jar: SourcesJar)(using Frame): PathStat < (Sync & Abort[FileSystemException]) =
    Path.runReadOnly(jar.path.stat)

  /** A class per name, each in a file of its own, as an outline of `jar` lists them. */
  private def outline(jar: SourcesJar, names: String*): Chunk[Definition] =
    Chunk
      .from(names)
      .zipWithIndex
      .map: (name, index) =>
        val entry = JarEntry(s"${name.replace('.', '/')}.scala")
        val location = Location.Dependency(jar.path, jar.artifact, jar.version, entry)
        val line = SourceLine(index + 1)
        Definition(DefinitionName(name), Kind.Class, location, line, LineRange(line, line), Signature(s"class $name"))
end IndexStoreTest
