package kometa.server

import kometa.domain.{
  Artifact,
  JarEntry,
  Module,
  ModuleClasspath,
  ModuleId,
  ModuleName,
  Platform,
  SourcesJar,
  Version
}
import kometa.server.domain.{ FetchFailed, SbtStart, SearchTextInput, Workspace }
import kyo.*
import kyo.McpHandler.ToolOutcome
import kyo.internal.Platform as KyoPlatform
import kyo.test.*

class SearchTextTest extends Test[Any]:
  private val ioScala = "package cats.effect\n\nclass IO:\n  def flatMap = ???\n"

  "a workspace search shows each matching line of its sources jars after the jar's coordinates, entry and line" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write(cache, "cats-effect_3", "3.7.1", "cats/effect/IO.scala" -> ioScala)
      outcome <- inWorkspace(cache, Chunk(jar), SearchTextInput("flat"))
    yield
      val expected = "cats-effect_3:3.7.1 cats/effect/IO.scala:4 in cats.effect.IO.flatMap\n        def flatMap = ???"
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a match shows the innermost definition whose lines contain it" in:
    val nested = "package cats.effect\n\nclass IO:\n  def flatMap =\n    ???\n"
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write(cache, "cats-effect_3", "3.7.1", "cats/effect/IO.scala" -> nested)
      outcome <- inWorkspace(cache, Chunk(jar), SearchTextInput("""\?\?\?"""))
    yield
      val expected = "cats-effect_3:3.7.1 cats/effect/IO.scala:5 in cats.effect.IO.flatMap\n        ???"
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a match outside every definition, such as an import, shows no symbol" in:
    val importing = "package cats.effect\n\nimport cats.syntax.all.*\n\nclass IO\n"
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write(cache, "cats-effect_3", "3.7.1", "cats/effect/IO.scala" -> importing)
      outcome <- inWorkspace(cache, Chunk(jar), SearchTextInput("syntax"))
    yield
      val expected = "cats-effect_3:3.7.1 cats/effect/IO.scala:3\n        import cats.syntax.all.*"
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a match in a jar still indexing when the search starts waits for its symbol" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write(cache, "cats-effect_3", "3.7.1", "cats/effect/IO.scala" -> ioScala)
      parsing <- Meter.initSemaphore(1)
      dependencies <- DependencyIndex.init(cache, parsing)
      // Holding the only permit keeps the jar indexing.
      (doneWhileIndexing, searching) <- parsing.run:
        for
          covered <- workspaces(cache, dependencies, Chunk(jar))
          searching <- Fiber.initUnscoped(SearchText.search(covered, dependencies, SearchTextInput("flat")))
          _ <- Async.sleep(100.millis)
          done <- searching.done
        yield (done, searching)
      outcome <- searching.get
    yield
      val expected = "cats-effect_3:3.7.1 cats/effect/IO.scala:4 in cats.effect.IO.flatMap\n        def flatMap = ???"
      assert(!doneWhileIndexing && !outcome.isError && text(outcome) == expected, text(outcome))

  "the same line in the same symbol of several versions of one artifact shows once, with the other versions" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      older <- write(cache, "cats-effect_3", "3.6.0", "cats/effect/IO.scala" -> ioScala)
      newer <- write(cache, "cats-effect_3", "3.7.1", "cats/effect/IO.scala" -> ioScala)
      outcome <- inWorkspace(cache, Chunk(older, newer), SearchTextInput("flat"))
    yield
      val expected =
        "cats-effect_3:3.6.0 cats/effect/IO.scala:4 (also 3.7.1) in cats.effect.IO.flatMap\n        def flatMap = ???"
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "versions of one artifact whose lines differ show each" in:
    val changed = "package cats.effect\n\nclass IO:\n  def flatMap(f: Int) = ???\n"
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      older <- write(cache, "cats-effect_3", "3.6.0", "cats/effect/IO.scala" -> ioScala)
      newer <- write(cache, "cats-effect_3", "3.7.1", "cats/effect/IO.scala" -> changed)
      outcome <- inWorkspace(cache, Chunk(older, newer), SearchTextInput("flat"))
    yield
      val expected =
        "cats-effect_3:3.6.0 cats/effect/IO.scala:4 in cats.effect.IO.flatMap\n        def flatMap = ???\n" +
          "cats-effect_3:3.7.1 cats/effect/IO.scala:4 in cats.effect.IO.flatMap\n        def flatMap(f: Int) = ???"
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "repeated lines in one jar stay apart when collapsing versions" in:
    val twice = "package p\n\nclass A:\n  def f =\n    ???\n    ???\n"
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      older <- write(cache, "a_3", "1", "p/A.scala" -> twice)
      newer <- write(cache, "a_3", "2", "p/A.scala" -> twice)
      outcome <- inWorkspace(cache, Chunk(older, newer), SearchTextInput("""\?\?\?"""))
    yield
      val expected =
        "a_3:1 p/A.scala:5 (also 2) in p.A.f\n        ???\na_3:1 p/A.scala:6 (also 2) in p.A.f\n        ???"
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a very long line shows cut around its match, marked with ellipses where cut" in:
    val line = "// " + "a" * 1000 + "needle" + "b" * 1000
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write(cache, "a_3", "1", "p/A.scala" -> s"$line\n")
      outcome <- inWorkspace(cache, Chunk(jar), SearchTextInput("needle"))
    yield
      val shown = text(outcome).linesIterator.toList.last.strip
      val cut = shown.startsWith("…a") && shown.contains("aneedleb") && shown.endsWith("b…")
      assert(!outcome.isError && cut && shown.length <= SearchText.maxLineLength + 2, text(outcome))

  "long lines that differ only outside the part shown show apart; identical ones show once" in:
    val line = "// " + "a" * 1000 + "needle" + "b" * 1000
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      first <- write(cache, "a_3", "1", "p/A.scala" -> s"$line\n")
      second <- write(cache, "a_3", "2", "p/A.scala" -> s"$line\n")
      third <- write(cache, "a_3", "3", "p/A.scala" -> s"${line}c\n")
      outcome <- inWorkspace(cache, Chunk(first, second, third), SearchTextInput("needle"))
    yield
      val shown = text(outcome).linesIterator.toList
      assert(
        !outcome.isError && shown.size == 4 &&
          shown(0) == "a_3:1 p/A.scala:1 (also 2)" && shown(2) == "a_3:3 p/A.scala:1" &&
          shown(1) == shown(3) && shown(1).contains("needle") && shown(1).length < line.length,
        text(outcome)
      )

  "an artifact search scans only the artifact's sources jar" in:
    for
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      jar <- write(folder, "cats-core_3", "2.10.0", "cats/Functor.scala" -> "package cats\n\ntrait Functor\n")
      outcome <- inArtifact("org.typelevel::cats-core:2.10.0", Result.succeed(Present(jar)), SearchTextInput("trait"))
    yield
      val expected = "cats-core_3:2.10.0 cats/Functor.scala:3 in cats.Functor\n        trait Functor"
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "an artifact with a module or workspaces is an error" in:
    val notFetched = Result.fail(FetchFailed("cs ran"))
    for
      module <- inArtifact("org.typelevel::cats-core", notFetched, SearchTextInput("IO", module = Present("core")))
      both <- inArtifact(
        "org.typelevel::cats-core",
        notFetched,
        SearchTextInput("IO", module = Present("core"), workspaces = Chunk("kometa"))
      )
    yield assert(
      module.isError && text(module) == "artifact can't be combined with module." &&
        both.isError && text(both) == "artifact can't be combined with module or workspaces.",
      s"${text(module)}\n${text(both)}"
    )

  "an artifact with no sources jar is an error naming its coordinates" in:
    inArtifact("org.typelevel::cats-core:2.10.0", Result.succeed(Absent), SearchTextInput("IO")).map: outcome =>
      val expected = "No sources jar is published for org.typelevel::cats-core:2.10.0."
      assert(outcome.isError && text(outcome) == expected, text(outcome))

  "an invalid pattern is an error saying which character to escape, before fetching" in:
    inArtifact("org.typelevel::cats-core", Result.fail(FetchFailed("cs ran")), SearchTextInput("flatMap(")).map:
      outcome =>
        val shown = text(outcome)
        assert(outcome.isError && shown.startsWith("Bad pattern: ") && shown.endsWith("escape it as `\\(`."), shown)

  "an invalid pattern no single character's escape fixes is an error saying how to escape" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      outcome <- inWorkspace(cache, jars = Chunk.empty, SearchTextInput("[a("))
    yield
      val shown = text(outcome)
      val expected = "Escape regex characters with `\\` to match them literally, e.g. `\\(` for `(`."
      assert(outcome.isError && shown.startsWith("Bad pattern: ") && shown.endsWith(expected), shown)

  "a pattern too slow on a line is an error saying to simplify it" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write(cache, "a_3", "1", "p/A.scala" -> ("a" * 20_000 + "\n"))
      outcome <- inWorkspace(cache, Chunk(jar), SearchTextInput("(a+)+b"))
    yield
      // Scala Native's java.util.regex runs on RE2, which is linear.
      if KyoPlatform.isNative then
        assert(!outcome.isError && text(outcome) == """No lines match "(a+)+b".""", text(outcome))
      else
        val expected = """Pattern "(a+)+b" is too slow: one line took too long to match. """ +
          "Simplify it, e.g. drop a leading `.*` or nested repeats like `(a+)+`."
        assert(outcome.isError && text(outcome) == expected, text(outcome))

  "a pattern overflowing the stack on a line is an error saying to use a character class" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write(cache, "a_3", "1", "p/A.scala" -> ("a" * 100_000 + "\n"))
      outcome <- inWorkspace(cache, Chunk(jar), SearchTextInput("(?:\\w|\\.)+x"))
    yield
      // RE2 on Scala Native doesn't backtrack, so it doesn't overflow.
      if KyoPlatform.isNative then
        assert(!outcome.isError && text(outcome) == """No lines match "(?:\w|\.)+x".""", text(outcome))
      else
        val expected = """Pattern "(?:\w|\.)+x" is too complex: matching one line overflowed the stack. """ +
          "Repeat a character class instead of alternatives, e.g. `[\\w.]+` instead of `(\\w|\\.)+`."
        assert(outcome.isError && text(outcome) == expected, text(outcome))

  "shows at most limit lines, then how many more matched" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      first <- write(cache, "cats-effect_3", "3.7.1", "cats/effect/IO.scala" -> "class IO\nclass IOApp\n")
      second <- write(cache, "fs2-core_3", "3.12.0", "fs2/Stream.scala" -> "class Stream\n")
      one <- inWorkspace(cache, Chunk(first, second), SearchTextInput("class", limit = 2))
      two <- inWorkspace(cache, Chunk(first, second), SearchTextInput("class", limit = 1))
    yield
      val shownOne = text(one).linesIterator.toList
      val shownTwo = text(two).linesIterator.toList
      assert(
        shownOne.size == 5 && shownOne.last == "… 1 more matching line, raise limit" &&
          shownTwo.size == 3 && shownTwo.last == "… 2 more matching lines, raise limit",
        s"${text(one)}\n\n${text(two)}"
      )

  "no matching line says so" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write(cache, "cats-effect_3", "3.7.1", "cats/effect/IO.scala" -> ioScala)
      outcome <- inWorkspace(cache, Chunk(jar), SearchTextInput("traverse"))
    yield assert(!outcome.isError && text(outcome) == """No lines match "traverse".""", text(outcome))

  "a module searches only the sources jars on its classpath" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      catsEffect <- write(cache, "cats-effect_3", "3.7.1", "cats/effect/IO.scala" -> "class IO\n")
      fs2 <- write(cache, "fs2-core_3", "3.12.0", "fs2/Stream.scala" -> "class Stream\n")
      classpaths = Chunk(holding("app", Chunk(catsEffect, fs2)), holding("core", Chunk(catsEffect)))
      outcome <- inWorkspace(
        cache,
        Chunk(catsEffect, fs2),
        SearchTextInput("class", module = Present("core")),
        classpaths
      )
    yield
      val expected = "cats-effect_3:3.7.1 cats/effect/IO.scala:1 in IO\n        class IO"
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a module searches only its own version of an Ivy artifact, though Ivy names every version's jars alike" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      older <- writeIvy(cache, "0.1.0", "p/A.scala" -> "class Old\n")
      newer <- writeIvy(cache, "0.2.0", "p/A.scala" -> "class New\n")
      binary = (version: String) => cache / s"org.example/models_3/$version/jars/models_3.jar"
      classpaths = Chunk(compiling("app", Chunk(binary("0.1.0"))), compiling("core", Chunk(binary("0.2.0"))))
      outcome <- inWorkspace(
        cache,
        Chunk(older, newer),
        SearchTextInput("class", module = Present("core")),
        classpaths
      )
    yield
      val expected = "models_3:0.2.0 p/A.scala:1 in New\n        class New"
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "an unknown module is an error naming the known ones" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar <- write(cache, "cats-effect_3", "3.7.1", "cats/effect/IO.scala" -> "class IO\n")
      classpaths = Chunk(holding("app", Chunk(jar)), holding("core", Chunk(jar)))
      outcome <- inWorkspace(cache, Chunk(jar), SearchTextInput("class", module = Present("nope")), classpaths)
    yield assert(outcome.isError && text(outcome) == "Unknown module: nope. Known: app, core.", text(outcome))

  "a workspace without sources jars says so" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      outcome <- inWorkspace(cache, jars = Chunk.empty, SearchTextInput("class"))
    yield assert(!outcome.isError && text(outcome) == "No dependency sources jars to search.", text(outcome))

  "a workspace search reads only the matched entries' definitions" in:
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      matching <- write(
        cache,
        "cats-effect_3",
        "3.7.1",
        "cats/effect/IO.scala" -> ioScala,
        "cats/effect/Other.scala" -> "class Other\n"
      )
      unmatched <- write(cache, "fs2-core_3", "3.12.0", "fs2/Stream.scala" -> "class Stream\n")
      dependencies <- DependencyIndex.init(cache)
      recording <- RecordingIndex.init(dependencies)
      covered <- workspaces(cache, recording, Chunk(matching, unmatched))
      outcome <- SearchText.search(covered, recording, SearchTextInput("flat"))
      requested <- recording.requested.get
    yield
      val expected = "cats-effect_3:3.7.1 cats/effect/IO.scala:4 in cats.effect.IO.flatMap\n        def flatMap = ???"
      assert(text(outcome) == expected, text(outcome))
      assert(requested == Chunk((matching, Set(JarEntry("cats/effect/IO.scala")))), requested.toString)

  "an artifact search reads only the matched entries' definitions" in:
    for
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      jar <- write(
        folder,
        "cats-core_3",
        "2.10.0",
        "cats/Functor.scala" -> "trait Functor\n",
        "cats/Other.scala" -> "trait Other\n"
      )
      cache <- Path.run(Path.tempDir("kometa-cache"))
      dependencies <- DependencyIndex.init(cache)
      recording <- RecordingIndex.init(dependencies)
      fetcher = FakeFetcher(Result.succeed(Present(jar)))
      outcome <- SearchText.inArtifact(
        "org.typelevel::cats-core:2.10.0",
        fetcher,
        FakeFinder(),
        recording,
        SearchTextInput("Functor")
      )
      requested <- recording.requested.get
    yield
      assert(!outcome.isError, text(outcome))
      assert(requested == Chunk((jar, Set(JarEntry("cats/Functor.scala")))), requested.toString)

  "with an unusable DB, a workspace search shows its matches without symbols, then that dependencies are unavailable" in:
    for
      cache <- UnusableCache.init
      jar <- write(cache, "cats-effect_3", "3.7.1", "cats/effect/IO.scala" -> ioScala)
      dependencies <- DependencyIndex.init(cache)
      covered <- workspaces(cache, dependencies, Chunk(jar))
      outcome <- SearchText.search(covered, dependencies, SearchTextInput("flat"))
      message <- UnusableCache.message(dependencies)
    yield
      val expected = s"cats-effect_3:3.7.1 cats/effect/IO.scala:4\n        def flatMap = ???\n$message"
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "with an unusable DB, an artifact search shows its matches without symbols, then that dependencies are unavailable" in:
    for
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      jar <- write(folder, "cats-core_3", "2.10.0", "cats/Functor.scala" -> "trait Functor\n")
      cache <- UnusableCache.init
      dependencies <- DependencyIndex.init(cache)
      fetcher = FakeFetcher(Result.succeed(Present(jar)))
      outcome <- SearchText.inArtifact(
        "org.typelevel::cats-core:2.10.0",
        fetcher,
        FakeFinder(),
        dependencies,
        SearchTextInput("Functor")
      )
      message <- UnusableCache.message(dependencies)
    yield
      val expected = s"cats-core_3:2.10.0 cats/Functor.scala:1\n        trait Functor\n$message"
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  /** Module `name`, compiling against the binaries of `jars`, each beside its sources jar. */
  private def holding(name: String, jars: Chunk[SourcesJar]): ModuleClasspath =
    compiling(name, jars.map(jar => Path(s"${jar.path.toString.stripSuffix("-sources.jar")}.jar")))

  /** Module `name`, compiling against `binaries`. */
  private def compiling(name: String, binaries: Chunk[Path]): ModuleClasspath =
    val module = Module(ModuleId(name), ModuleName(name), name, Platform.Jvm, isSbtBuild = false, isTest = false)
    ModuleClasspath(module, Path(s"/repos/app/$name/classes"), binaries)

  /** search-text's answer for `artifact`, whose sources jar fetches as `fetched`. */
  private def inArtifact(artifact: String, fetched: Result[FetchFailed, Maybe[SourcesJar]], input: SearchTextInput)(
      using Frame
  ): ToolOutcome < (Async & Scope & Abort[FileSystemException]) =
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      dependencies <- DependencyIndex.init(cache)
      outcome <- SearchText.inArtifact(artifact, FakeFetcher(fetched), FakeFinder(), dependencies, input)
    yield outcome

  /** search-text's answer in a workspace whose last fetch saved `jars` and `classpaths` in `cache`. */
  private def inWorkspace(
      cache: Path,
      jars: Chunk[SourcesJar],
      input: SearchTextInput,
      classpaths: Chunk[ModuleClasspath] = Chunk.empty
  )(using Frame): ToolOutcome < (Async & Scope & Abort[FileSystemException]) =
    for
      dependencies <- DependencyIndex.init(cache)
      covered <- workspaces(cache, dependencies, jars, classpaths)
      outcome <- SearchText.search(covered, dependencies, input)
    yield outcome

  /** One workspace whose last fetch saved `jars` and `classpaths` in `cache`. */
  private def workspaces(
      cache: Path,
      dependencies: DependencyIndex,
      jars: Chunk[SourcesJar],
      classpaths: Chunk[ModuleClasspath] = Chunk.empty
  )(using Frame): Chunk[Workspace] < (Async & Scope & Abort[FileSystemException]) =
    for
      repository <- Path.run(Path.tempDir("kometa-workspace"))
      _ <- SavedJars.write(cache, repository, jars)
      _ <- SavedJars.writeClasspaths(cache, repository, classpaths)
      workspaces <- Workspaces.init(
        Chunk(repository),
        dependencies,
        cache,
        SbtStart.OnFirstCall,
        start = _ => Kyo.unit,
        shutdown = _ => Kyo.unit
      )
    yield workspaces.all

  /** A sources jar of `artifact` at `version` in `folder`, holding `entries`. */
  private def write(folder: Path, artifact: String, version: String, entries: (String, String)*)(using
      Frame
  ): SourcesJar < (Sync & Abort[FileSystemException]) =
    val jar = SourcesJar(folder / s"$artifact-$version-sources.jar", Artifact(artifact), Present(Version(version)))
    TestJar.write(jar.path, entries*).andThen(jar)

  /** Version `version` of `models_3`'s sources jar, in an Ivy layout in `folder`, holding `entries`. */
  private def writeIvy(folder: Path, version: String, entries: (String, String)*)(using
      Frame
  ): SourcesJar < (Sync & Abort[FileSystemException]) =
    val path = folder / s"org.example/models_3/$version/srcs/models_3-sources.jar"
    val jar = SourcesJar(path, Artifact("models_3"), Present(Version(version)))
    TestJar.write(jar.path, entries*).andThen(jar)

  private def text(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString
end SearchTextTest
