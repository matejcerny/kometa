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
      found <- allDefinitions(store, jar, stamp)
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
      byFirst <- allDefinitions(first, jar, stamp)
      bySecond <- allDefinitions(second, jar, stamp)
    yield assert(byFirst == Present(definitions) && bySecond == Present(definitions), s"$byFirst $bySecond")

  "a published jar's quotes, parameter markers and control characters read back unchanged" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write("cats/effect/IO.scala" -> "class IO\n")
      stamp <- stat(jar)
      signature = Signature("def it's(char: Char = '\\'', text: String = \"''\", any: Option[?] = ?1 :a $a @a\u0000)")
      definitions = outline(jar, names = "cats.effect.IO's").map(_.copy(signature = signature))
      _ <- store.publish(jar.path, stamp, definitions)
      found <- allDefinitions(store, jar, stamp)
    yield assert(found == Present(definitions), s"$found")

  "a failed publish of a big jar reports only the start of its SQL" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      other <- SqlClient.init(s"sqlite://${folder / "index.db"}")
      _ <- DB.run(other)(DB.executeRaw("DROP TABLE definition"))
      jar <- write("big/Big.scala" -> "class Big\n")
      stamp <- stat(jar)
      result <- Abort.run[SqlException](store.publish(jar.path, stamp, outline(jar, names = bigNames*)))
    yield
      val message = result.failure.fold("")(_.getMessage)
      assert(message.contains("no such table") && message.length < 2_000, message.take(2_000))

  "a jar with no definitions is indexed once published" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write()
      stamp <- stat(jar)
      _ <- store.publish(jar.path, stamp, Chunk.empty)
      has <- store.has(jar.path, stamp)
      found <- allDefinitions(store, jar, stamp)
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
      stale <- allDefinitions(store, jar, after)
      changed = outline(jar, names = "cats.effect.IO", "cats.effect.IOApp")
      _ <- store.publish(jar.path, after, changed)
      found <- allDefinitions(store, jar, after)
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
      found <- allDefinitions(store, jar, stamp)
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
      found <- allDefinitions(store, jar, newer)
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
      found <- allDefinitions(first, jar, stamp)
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
      bigFound <- allDefinitions(second, big, bigStamp)
      smallFound <- allDefinitions(first, small, smallStamp)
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
        found <- Kyo.foreach(jars.indices)(index => allDefinitions(store, jars(index), stamps(index)))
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

  "a search across jars gives each one's matches in outline order, in the order the jars are given" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      first <- write("cats/effect/IO.scala" -> "class IO\n")
      second <- write("fs2/io/Io.scala" -> "class Io\n")
      firstStamp <- stat(first)
      secondStamp <- stat(second)
      firstDefinitions = outline(first, names = "cats.effect.IO", "cats.effect.Async", "cats.effect.IOApp")
      secondDefinitions = outline(second, names = "fs2.io.Io", "fs2.Stream", "fs2.io.MyIo")
      _ <- store.publish(first.path, firstStamp, firstDefinitions)
      _ <- store.publish(second.path, secondStamp, secondDefinitions)
      found <- store.search(
        Chunk(second -> secondStamp, first -> firstStamp),
        query = "io",
        kinds = Set.empty,
        limit = Int.MaxValue
      )
    yield
      val expected = Chunk(
        Present(Chunk(secondDefinitions(0), secondDefinitions(2))),
        Present(Chunk(firstDefinitions(0), firstDefinitions(2)))
      )
      assert(found == expected, found.toString)

  "a search across jars finds nothing in those not indexed at their stamp, and no matches in an empty index" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      indexed <- write("cats/effect/IO.scala" -> "class IO\n")
      stale <- write("cats/effect/IO.scala" -> "class IO\n")
      unindexed <- write("cats/effect/IO.scala" -> "class IO\n")
      empty <- write()
      indexedStamp <- stat(indexed)
      before <- stat(stale)
      unindexedStamp <- stat(unindexed)
      emptyStamp <- stat(empty)
      definitions = outline(indexed, names = "cats.effect.IO")
      _ <- store.publish(indexed.path, indexedStamp, definitions)
      _ <- store.publish(stale.path, before, outline(stale, names = "cats.effect.IO"))
      _ <- store.publish(empty.path, emptyStamp, Chunk.empty)
      _ <- TestJar.write(stale.path, "cats/effect/IO.scala" -> "class IO\nclass IOApp\n")
      after <- stat(stale)
      found <- store.search(
        Chunk(stale -> after, indexed -> indexedStamp, unindexed -> unindexedStamp, empty -> emptyStamp),
        query = "IO",
        kinds = Set.empty,
        limit = Int.MaxValue
      )
    yield
      assert(before != after, s"$before $after")
      assert(found == Chunk(Absent, Present(definitions), Absent, Present(Chunk.empty)), found.toString)

  "a search across jars filters by kind and matches substrings only in simple names" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      first <- write("cats/effect/IO.scala" -> "class IO\n")
      second <- write("fs2/io/Io.scala" -> "class Io\n")
      firstStamp <- stat(first)
      secondStamp <- stat(second)
      firstDefinitions = outline(first, names = "cats.effect.IO", "cats.io.Other", "cats.effect.IOApp")
        .map(definition =>
          if definition.name.value.endsWith("IOApp") then definition.copy(kind = Kind.Trait) else definition
        )
      secondDefinitions = outline(second, names = "fs2.io.Stream", "fs2.io.IoTrait")
        .map(definition => definition.copy(kind = Kind.Trait))
      _ <- store.publish(first.path, firstStamp, firstDefinitions)
      _ <- store.publish(second.path, secondStamp, secondDefinitions)
      jars = Chunk(first -> firstStamp, second -> secondStamp)
      anyKind <- store.search(jars, query = "io", kinds = Set.empty, limit = Int.MaxValue)
      traits <- store.search(jars, query = "IO", kinds = Set(Kind.Trait), limit = Int.MaxValue)
    yield
      assert(
        anyKind == Chunk(Present(Chunk(firstDefinitions(0), firstDefinitions(2))), Present(secondDefinitions.drop(1))),
        anyKind.toString
      )
      assert(
        traits == Chunk(Present(Chunk(firstDefinitions(2))), Present(secondDefinitions.drop(1))),
        traits.toString
      )

  "a search across jars matches Unicode substrings and full-name prefixes ignoring case" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write("café/Été.scala" -> "class Été\n")
      stamp <- stat(jar)
      definitions = outline(jar, names = "Café.Été", "Café.Résumé")
      _ <- store.publish(jar.path, stamp, definitions)
      substring <- store.search(Chunk(jar -> stamp), query = "TÉ", kinds = Set.empty, limit = Int.MaxValue)
      prefix <- store.search(Chunk(jar -> stamp), query = "CAFÉ.É", kinds = Set.empty, limit = Int.MaxValue)
    yield
      val expected = Chunk(Present(definitions.take(1)))
      assert(substring == expected, substring.toString)
      assert(prefix == expected, prefix.toString)

  "a search across jars matches one-character queries, symbolic ones too" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write("kyo/Pending.scala" -> "type <\n")
      stamp <- stat(jar)
      definitions = outline(jar, names = "kyo.<", "kyo.Abort", "kyo.Sync", "kyo.|")
      _ <- store.publish(jar.path, stamp, definitions)
      symbolic <- store.search(Chunk(jar -> stamp), query = "<", kinds = Set.empty, limit = Int.MaxValue)
      letter <- store.search(Chunk(jar -> stamp), query = "a", kinds = Set.empty, limit = Int.MaxValue)
    yield
      assert(symbolic == Chunk(Present(definitions.take(1))), symbolic.toString)
      assert(letter == Chunk(Present(definitions.slice(1, 2))), letter.toString)

  "a search across jars keeps the best exact, then prefix, then contains matches up to the limit" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write("fs2/io/Io.scala" -> "class Io\n")
      stamp <- stat(jar)
      definitions = outline(jar, names = "fs2.MyIo", "io.Other", "fs2.IoApp", "fs2.Stream", "fs2.Io")
      _ <- store.publish(jar.path, stamp, definitions)
      found <- store.search(Chunk(jar -> stamp), query = "Io", kinds = Set.empty, limit = 3)
    yield
      val expected = Chunk(Present(Chunk(definitions(1), definitions(2), definitions(4))))
      assert(found == expected && kept(Chunk(definitions), query = "Io", limit = 3) == expected, found.toString)

  "a search across jars prefers matching case within exact, prefix and contains matches" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write("fs2/io/Io.scala" -> "class Io\n")
      stamp <- stat(jar)
      names = Chunk("x.Io", "x.IO", "x.IoApp", "x.IoIO", "x.IOApp", "IO.Other", "x.MyIo", "x.MyIO")
      // `i\u0307` lowercases like `İ`, which lowercases to two characters.
      definitions = outline(jar, (names ++ Chunk("x.i\u0307o", "x.İo"))*)
      _ <- store.publish(jar.path, stamp, definitions)
      found <- Kyo.foreach(1 to names.size)(limit =>
        store.search(Chunk(jar -> stamp), query = "IO", kinds = Set.empty, limit)
      )
      dotted <- store.search(Chunk(jar -> stamp), query = "İo", kinds = Set.empty, limit = 1)
    yield
      val ranked = DependencyIndex.best(definitions, query = "IO", kinds = Set.empty, limit = Int.MaxValue)
      val order = Chunk("x.IO", "x.Io", "x.IOApp", "IO.Other", "x.IoApp", "x.IoIO", "x.MyIO", "x.MyIo")
      assert(ranked.map(_.name.value) == order, ranked.toString)
      val expected = (1 to names.size).map(limit => kept(Chunk(definitions), query = "IO", limit))
      assert(found == expected, found.toString)
      assert(dotted == Chunk(Present(definitions.takeRight(1))), dotted.toString)

  "a search across jars matches case only at the rank it matches ignoring case" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      jar <- write("p/X.scala" -> "class X\n")
      stamp <- stat(jar)
      // `ΑΣ` lowercases to `ας`, so `ΑΣας` is a prefix match only before lowercasing.
      definitions = outline(jar, names = "p.ΑΣας", "p.xΑΣ")
      _ <- store.publish(jar.path, stamp, definitions)
      found <- store.search(Chunk(jar -> stamp), query = "ΑΣ", kinds = Set.empty, limit = 1)
    yield
      val expected = Chunk(Present(definitions.takeRight(1)))
      assert(found == expected && kept(Chunk(definitions), query = "ΑΣ", limit = 1) == expected, found.toString)

  "a search across jars breaks ties by jar order and keeps the kept definitions' copies in every jar" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      first <- write("fs2/io/Io.scala" -> "class Io\n")
      second <- write("fs2/io/Io.scala" -> "class Io\n")
      firstStamp <- stat(first)
      secondStamp <- stat(second)
      firstDefinitions = outline(first, names = "y.Io", "x.Io")
      secondDefinitions = outline(second, names = "z.Io", "w.Io", "x.Io")
      _ <- store.publish(second.path, secondStamp, secondDefinitions)
      _ <- store.publish(first.path, firstStamp, firstDefinitions)
      jars = Chunk(first -> firstStamp, second -> secondStamp)
      found <- Kyo.foreach(1 to 4)(limit => store.search(jars, query = "Io", kinds = Set.empty, limit))
    yield
      val copies = Chunk(Present(firstDefinitions), Present(secondDefinitions.takeRight(1)))
      val expected = (1 to 4).map(limit => kept(Chunk(firstDefinitions, secondDefinitions), query = "Io", limit))
      assert(found == expected && expected(1) == copies, found.toString)

  "a search across jars keeps as many definitions when a jar has one twice" in:
    for
      folder <- Path.run(Path.tempDir("kometa-store"))
      store <- IndexStore.init(folder / "index.db", version)
      first <- write("fs2/io/Io.scala" -> "class Io\n")
      second <- write("fs2/io/Io.scala" -> "class Io\n")
      firstStamp <- stat(first)
      secondStamp <- stat(second)
      firstDefinitions = outline(first, names = "x.Io", "x.Io", "x.IoApp")
      secondDefinitions = outline(second, names = "x.IoBar")
      _ <- store.publish(first.path, firstStamp, firstDefinitions)
      _ <- store.publish(second.path, secondStamp, secondDefinitions)
      jars = Chunk(first -> firstStamp, second -> secondStamp)
      found <- Kyo.foreach(1 to 3)(limit => store.search(jars, query = "Io", kinds = Set.empty, limit))
    yield
      val expected = (1 to 3).map(limit => kept(Chunk(firstDefinitions, secondDefinitions), query = "Io", limit))
      assert(found == expected && expected(1) == Chunk(Present(firstDefinitions), Present(Chunk.empty)), found.toString)

  private val version = OutlineVersion(1)

  private val bigNames = (1 to 100_000).map(number => s"big.Big$number")

  /** What `DependencyIndex` keeps of `jars`' definitions for `query` and `limit`, each jar's in outline order. */
  private def kept(jars: Chunk[Chunk[Definition]], query: String, limit: Int): Chunk[Maybe[Chunk[Definition]]] =
    val best = DependencyIndex.best(jars.flatten, query, kinds = Set.empty, limit).toSet
    jars.map(definitions => Present(definitions.filter(best.contains)))

  /** `jar`'s definitions in outline order, Absent unless `store` has it at `stamp`. */
  private def allDefinitions(store: IndexStore, jar: SourcesJar, stamp: PathStat)(using
      Frame
  ): Maybe[Chunk[Definition]] < (Async & Abort[SqlException]) =
    store.search(Chunk(jar -> stamp), query = "", kinds = Set.empty, limit = Int.MaxValue).map(_.headMaybe.flatten)

  /** `jar`'s definitions once `store` has them. */
  private def published(store: IndexStore, jar: SourcesJar, stamp: PathStat)(using
      Frame
  ): Chunk[Definition] < (Async & Abort[SqlException]) =
    allDefinitions(store, jar, stamp)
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
