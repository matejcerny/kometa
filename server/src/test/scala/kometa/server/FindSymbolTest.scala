package kometa.server

import kometa.TestRepository.*
import kometa.domain.{
  Artifact,
  Definition,
  DefinitionName,
  FailedFile,
  GitFailed,
  IndexSnapshot,
  JarEntry,
  Kind,
  LineRange,
  Location,
  ParseError,
  Signature,
  SourceLine,
  SourcesJar,
  Version
}
import kometa.sbt.{ FakeSbtServer, ignoredOnNativeMac }
import kometa.server.domain.{ DependencyMatches, FetchFailed, FindSymbolInput, Indexed, SbtStart, WorkspaceName }
import kyo.*
import kyo.McpHandler.ToolOutcome
import kyo.test.*

class FindSymbolTest extends Test[Any]:
  private val flatMap = Definition(
    name = DefinitionName("cats.effect.IO.flatMap"),
    kind = Kind.Method,
    location = Location.Workspace(Path("core/src/main/scala/cats/effect/IO.scala")),
    line = SourceLine(120),
    lines = LineRange(SourceLine(120), SourceLine(120)),
    signature = Signature("def flatMap[B](f: A => IO[B]): IO[B]")
  )
  private val io = Definition(
    name = DefinitionName("cats.effect.IO"),
    kind = Kind.Class,
    location = Location.Workspace(Path("core/src/main/scala/cats/effect/IO.scala")),
    line = SourceLine(10),
    lines = LineRange(SourceLine(10), SourceLine(10)),
    signature = Signature("sealed abstract class IO[+A]")
  )
  private val catsEffect = indexed("cats-effect", IndexSnapshot(Chunk(flatMap, io), failedFiles = Chunk.empty))
  private val noDependencies = DependencyMatches.Found(Chunk.empty, pending = 0)

  "each hit is a line with kind, name and absolute location, then the signature" in:
    val outcome = FindSymbol.reply(Chunk(catsEffect), noDependencies, FindSymbolInput("flatMap"))
    val expected =
      """method  cats.effect.IO.flatMap  /repos/cats-effect/core/src/main/scala/cats/effect/IO.scala:120
        |        def flatMap[B](f: A => IO[B]): IO[B]""".stripMargin
    assert(!outcome.isError && text(outcome) == expected, outcome.toString)

  "a dependency hit shows artifact, version and the file inside the jar" in:
    val dependencies = DependencyMatches.Found(Chunk(inJar(flatMap)), pending = 0)
    val outcome = FindSymbol.reply(Chunk(empty("cats-effect")), dependencies, FindSymbolInput("flatMap"))
    val expected =
      """method  cats.effect.IO.flatMap  cats-effect_3:3.7.1 cats/effect/IO.scala:120
        |        def flatMap[B](f: A => IO[B]): IO[B]""".stripMargin
    assert(!outcome.isError && text(outcome) == expected, outcome.toString)

  "workspace hits come before dependency hits that match as well, then the limit applies" in:
    val ioApp = flatMap.copy(name = DefinitionName("cats.effect.IOApp"), kind = Kind.Trait)
    val dependencies = DependencyMatches.Found(Chunk(inJar(io), inJar(ioApp)), pending = 0)
    val workspace =
      indexed("kyo", IndexSnapshot(Chunk(io.copy(name = DefinitionName("kyo.IO"))), failedFiles = Chunk.empty))
    val outcome = FindSymbol.reply(Chunk(workspace), dependencies, FindSymbolInput("io", limit = 2))
    val hits = text(outcome).linesIterator.filterNot(_.startsWith(" ")).map(_.split("  ")(1)).toList
    assert(hits == List("kyo.IO", "cats.effect.IO"), text(outcome))

  "a definition's copies in other jars join its line and count once toward the limit" in:
    val ioApp = flatMap.copy(name = DefinitionName("cats.effect.IOApp"), kind = Kind.Trait)
    val copies = Chunk(inJar(io), inJar(io, version = "3.6.0"), inJar(io, artifact = "cats-effect_2.13"))
    val dependencies = DependencyMatches.Found(copies :+ inJar(ioApp), pending = 0)
    val outcome = FindSymbol.reply(Chunk(empty("cats-effect")), dependencies, FindSymbolInput("io", limit = 2))
    val hits = text(outcome).linesIterator.filterNot(_.startsWith(" ")).toList
    val expected = List(
      "class  cats.effect.IO  cats-effect_3:3.7.1 cats/effect/IO.scala:10 (also 3.6.0, cats-effect_2.13:3.7.1)",
      "trait  cats.effect.IOApp  cats-effect_3:3.7.1 cats/effect/IO.scala:120"
    )
    assert(hits == expected, text(outcome))

  "a dependency's overloads stay apart" in:
    val overload = flatMap.copy(signature = Signature("def flatMap[B](f: A => B): IO[B]"))
    val dependencies = DependencyMatches.Found(Chunk(inJar(flatMap), inJar(overload)), pending = 0)
    val outcome = FindSymbol.reply(Chunk(empty("cats-effect")), dependencies, FindSymbolInput("flatMap"))
    val signatures = text(outcome).linesIterator.filter(_.startsWith(" ")).map(_.trim).toList
    assert(signatures == List(flatMap.signature, overload.signature), text(outcome))

  "same-key definitions in one jar, as a class's and its companion's members, stay apart" in:
    val companions = Chunk(flatMap, flatMap.copy(line = SourceLine(300)))
    val copies = companions.map(inJar(_)) ++ companions.map(inJar(_, version = "3.6.0"))
    val dependencies = DependencyMatches.Found(copies, pending = 0)
    val outcome = FindSymbol.reply(Chunk(empty("cats-effect")), dependencies, FindSymbolInput("flatMap", limit = 2))
    val hits = text(outcome).linesIterator.filterNot(_.startsWith(" ")).toList
    val expected = List(
      "method  cats.effect.IO.flatMap  cats-effect_3:3.7.1 cats/effect/IO.scala:120 (also 3.6.0)",
      "method  cats.effect.IO.flatMap  cats-effect_3:3.7.1 cats/effect/IO.scala:300 (also 3.6.0)"
    )
    assert(hits == expected, text(outcome))

  "jars still indexing are counted last" in:
    val dependencies = DependencyMatches.Found(Chunk(inJar(flatMap)), pending = 12)
    val outcome = FindSymbol.reply(Chunk(empty("cats-effect")), dependencies, FindSymbolInput("flatMap"))
    val lines = text(outcome).linesIterator.toList
    assert(lines.head.startsWith("method  ") && lines.last == "12 jars still indexing.", text(outcome))

  "kinds filter the hits, ignoring case" in:
    val outcome = FindSymbol.reply(Chunk(catsEffect), noDependencies, FindSymbolInput("io", kinds = Chunk("CLASS")))
    assert(text(outcome).startsWith("class  cats.effect.IO  ") && !text(outcome).contains("flatMap"), text(outcome))

  "an unknown kind is an error listing the known ones" in:
    val outcome = FindSymbol.reply(Chunk(catsEffect), noDependencies, FindSymbolInput("io", kinds = Chunk("function")))
    assert(outcome.isError && text(outcome).contains("function") && text(outcome).contains("method"), text(outcome))

  "no hits says so" in:
    val outcome = FindSymbol.reply(Chunk(catsEffect), noDependencies, FindSymbolInput("missing"))
    assert(!outcome.isError && text(outcome) == """No symbols match "missing".""", text(outcome))

  "files that failed to parse are named by absolute path" in:
    val failed = FailedFile(Path("src/Broken.scala"), ParseError("3:5: expected ="))
    val snapshot = IndexSnapshot(Chunk(flatMap), failedFiles = Chunk(failed))
    val outcome = FindSymbol.reply(Chunk(indexed("cats-effect", snapshot)), noDependencies, FindSymbolInput("flatMap"))
    val lastLine = text(outcome).linesIterator.toList.last
    assert(lastLine == "  /repos/cats-effect/src/Broken.scala: 3:5: expected =", text(outcome))

  "ranks and limits hits across workspaces" in:
    val ioApp = flatMap.copy(name = DefinitionName("cats.effect.IOApp"), kind = Kind.Trait)
    val kyo =
      indexed("kyo", IndexSnapshot(Chunk(ioApp, io.copy(name = DefinitionName("kyo.IO"))), failedFiles = Chunk.empty))
    val outcome = FindSymbol.reply(
      Chunk(indexed("cats-effect", IndexSnapshot(Chunk(ioApp), failedFiles = Chunk.empty)), kyo),
      noDependencies,
      FindSymbolInput("io", limit = 2)
    )
    val hits = text(outcome).linesIterator.filterNot(_.startsWith(" ")).map(_.split("  ").drop(1).mkString("  "))
    val expected = List(
      "kyo.IO  /repos/kyo/core/src/main/scala/cats/effect/IO.scala:10",
      "cats.effect.IOApp  /repos/cats-effect/core/src/main/scala/cats/effect/IO.scala:120"
    )
    assert(hits.toList == expected, text(outcome))

  "a file seen from a workspace and its subfolder's workspace counts once" in:
    val failed = FailedFile(Path("core/src/Broken.scala"), ParseError("3:5: expected ="))
    val repository = indexed("cats-effect", IndexSnapshot(Chunk(flatMap, io), failedFiles = Chunk(failed)))
    val core = Indexed(
      WorkspaceName("core"),
      Path("/repos/cats-effect/core"),
      Right(
        IndexSnapshot(
          Chunk(flatMap.copy(location = Location.Workspace(Path("src/main/scala/cats/effect/IO.scala")))),
          failedFiles = Chunk(failed.copy(path = Path("src/Broken.scala")))
        )
      )
    )
    val outcome = FindSymbol.reply(Chunk(repository, core), noDependencies, FindSymbolInput("io"))
    val lines = text(outcome).linesIterator.toList
    val expected = List(
      "class  cats.effect.IO  /repos/cats-effect/core/src/main/scala/cats/effect/IO.scala:10",
      "        sealed abstract class IO[+A]",
      "method  cats.effect.IO.flatMap  /repos/cats-effect/core/src/main/scala/cats/effect/IO.scala:120",
      "        def flatMap[B](f: A => IO[B]): IO[B]",
      "Failed to parse, searched by their last good symbols:",
      "  /repos/cats-effect/core/src/Broken.scala: 3:5: expected ="
    )
    assert(lines == expected, text(outcome))

  "a workspace whose files could not be listed is skipped and named" in:
    val metals = Indexed(WorkspaceName("metals"), Path("/repos/metals"), Left(GitFailed("git ls-files failed: boom")))
    val outcome = FindSymbol.reply(Chunk(catsEffect, metals), noDependencies, FindSymbolInput("flatMap"))
    val lines = text(outcome).linesIterator.toList
    assert(
      !outcome.isError && lines.head.startsWith(
        "method  "
      ) && lines.last == "Skipped metals: git ls-files failed: boom",
      text(outcome)
    )

  "every workspace skipped is an error" in:
    val metals = Indexed(WorkspaceName("metals"), Path("/repos/metals"), Left(GitFailed("git ls-files failed: boom")))
    val outcome = FindSymbol.reply(Chunk(metals), noDependencies, FindSymbolInput("flatMap"))
    assert(outcome.isError && text(outcome) == "Skipped metals: git ls-files failed: boom", text(outcome))

  /** `definition` in a sources jar, by default cats-effect_3 3.7.1's. */
  private def inJar(definition: Definition, artifact: String = "cats-effect_3", version: String = "3.7.1"): Definition =
    val jar = Path(s"/cache/$artifact/$version/$artifact-$version-sources.jar")
    definition.copy(location =
      Location.Dependency(jar, Artifact(artifact), Present(Version(version)), JarEntry("cats/effect/IO.scala"))
    )

  private def empty(name: String): Indexed =
    indexed(name, IndexSnapshot(Chunk.empty, failedFiles = Chunk.empty))

  "once the build loads, its sources jars are searched".ignoredOnNativeMac in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      cache <- Path.run(Path.tempDir("kometa-cache"))
      jar = cache / "cats-effect_3/3.7.1/cats-effect_3-3.7.1-sources.jar"
      _ <- TestJar.write(jar, "cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n")
      target = """{"id":{"uri":"file:/work/#core/Compile"},"displayName":"core","tags":[],"languageIds":["scala"],
                 |"dependencies":[],"capabilities":{},"dataKind":"scala",
                 |"data":{"scalaVersion":"3.9.0","platform":1}}""".stripMargin
      dependencySources = s"""{"items":[{"target":{"uri":"file:/work/#core/Compile"},"sources":["file:$jar"]}]}"""
      _ <- FakeSbtServer.init(
        repository,
        Map(
          "bspWorkspaceBuildTargets" -> FakeSbtServer.answer(s"""{"targets":[$target]}"""),
          "bspBuildTargetSources file:/work/#core/Compile" -> FakeSbtServer.answer("""{"items":[]}"""),
          "bspBuildTargetDependencySources file:/work/#core/Compile" -> FakeSbtServer.answer(dependencySources)
        )
      )
      dependencies <- DependencyIndex.init(cache)
      workspaces <- Workspaces.init(
        Chunk(repository),
        dependencies,
        cache,
        SbtStart.OnFirstCall,
        start = _ => Kyo.unit,
        shutdown = _ => Kyo.unit
      )
      _ <- workspaces.all.head.listing.modules
      found <- searchedUntil(workspaces, dependencies, FindSymbolInput("IO"))(_.contains("cats-effect_3"))
    yield
      val expected = "class  cats.effect.IO  cats-effect_3:3.7.1 cats/effect/IO.scala:3\n        class IO"
      assert(found == expected, found)

  "an artifact's sources jar is searched" in:
    for
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      jar = SourcesJar(folder / "cats-core_3-2.10.0-sources.jar", Artifact("cats-core_3"), Present(Version("2.10.0")))
      _ <- TestJar.write(jar.path, "cats/Functor.scala" -> "package cats\n\ntrait Functor\n")
      outcome <- inArtifact("org.typelevel::cats-core:2.10.0", Result.succeed(Present(jar)), FindSymbolInput("Functor"))
    yield
      val expected = "trait  cats.Functor  cats-core_3:2.10.0 cats/Functor.scala:3\n        trait Functor"
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a Java artifact's sources jar is searched" in:
    for
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      jar = SourcesJar(folder / "guava-33.0.0-jre-sources.jar", Artifact("guava"), Present(Version("33.0.0-jre")))
      _ <- TestJar.write(jar.path, "com/google/common/base/Strings.java" -> stringsJava)
      input = FindSymbolInput("isNullOrEmpty")
      outcome <- inArtifact("com.google.guava:guava:33.0.0-jre", Result.succeed(Present(jar)), input)
    yield
      val expected =
        """method  com.google.common.base.Strings.isNullOrEmpty  guava:33.0.0-jre com/google/common/base/Strings.java:4
          |        public static boolean isNullOrEmpty(String string)""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "an artifact with workspaces is an error" in:
    val input = FindSymbolInput("Functor", workspaces = Chunk("kometa"))
    inArtifact("org.typelevel::cats-core:2.10.0", Result.fail(FetchFailed("cs ran")), input).map: outcome =>
      assert(outcome.isError && text(outcome) == "artifact can't be combined with workspaces.", text(outcome))

  "an artifact in a shape cs doesn't take is an error" in:
    inArtifact("-x:y:1", Result.fail(FetchFailed("cs ran")), FindSymbolInput("Functor")).map: outcome =>
      assert(outcome.isError && text(outcome).startsWith("Bad artifact: -x:y:1. It starts with `-`."), text(outcome))

  "an artifact with no sources jar is an error naming its coordinates" in:
    inArtifact("org.typelevel::cats-core:2.10.0", Result.succeed(Absent), FindSymbolInput("Functor")).map: outcome =>
      val expected = "No sources jar is published for org.typelevel::cats-core:2.10.0."
      assert(outcome.isError && text(outcome) == expected, text(outcome))

  "a failed fetch is an error with cs's message" in:
    val failed = FetchFailed("Resolution error: Error downloading no.such:thing:1.0")
    inArtifact("no.such:thing:1.0", Result.fail(failed), FindSymbolInput("Functor")).map: outcome =>
      assert(outcome.isError && text(outcome) == failed.message, text(outcome))

  "with an unusable DB, a workspace search shows the workspace's hits, then that dependencies are unavailable" in:
    for
      cache <- UnusableCache.init
      dependencies <- DependencyIndex.init(cache)
      workspace <- UnusableCache.workspace(
        cache,
        dependencies,
        "src/Shapes.scala" -> "package shapes\n\nclass Circle\n"
      )
      outcome <- FindSymbol.search(Chunk(workspace), dependencies, FindSymbolInput("Circle"))
      message <- UnusableCache.message(dependencies)
    yield
      val expected = s"class  shapes.Circle  ${workspace.path}/src/Shapes.scala:3\n        class Circle\n$message"
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "with an unusable DB, an artifact search is an error saying dependencies are unavailable" in:
    for
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      jar = SourcesJar(folder / "cats-core_3-2.10.0-sources.jar", Artifact("cats-core_3"), Present(Version("2.10.0")))
      _ <- TestJar.write(jar.path, "cats/Functor.scala" -> "package cats\n\ntrait Functor\n")
      cache <- UnusableCache.init
      dependencies <- DependencyIndex.init(cache)
      fetcher = FakeFetcher(Result.succeed(Present(jar)))
      outcome <- FindSymbol.inArtifact(
        "org.typelevel::cats-core:2.10.0",
        fetcher,
        FakeFinder(),
        dependencies,
        FindSymbolInput("Functor")
      )
      message <- UnusableCache.message(dependencies)
    yield assert(outcome.isError && text(outcome) == message, text(outcome))

  private val stringsJava =
    """package com.google.common.base;
      |
      |public final class Strings {
      |  public static boolean isNullOrEmpty(String string) {
      |    return string == null || string.isEmpty();
      |  }
      |}
      |""".stripMargin

  /** find-symbol's answer for `artifact`, whose sources jar fetches as `fetched`. */
  private def inArtifact(artifact: String, fetched: Result[FetchFailed, Maybe[SourcesJar]], input: FindSymbolInput)(
      using Frame
  ): ToolOutcome < (Async & Scope & Abort[FileSystemException]) =
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      dependencies <- DependencyIndex.init(cache)
      outcome <- FindSymbol.inArtifact(artifact, FakeFetcher(fetched), FakeFinder(), dependencies, input)
    yield outcome

  /** Searches until `done` holds for the reply's text, for at most 5 seconds. */
  private def searchedUntil(workspaces: Workspaces, dependencies: DependencyIndex, input: FindSymbolInput)(
      done: String => Boolean
  )(using Frame): String < (Async & Abort[Timeout]) =
    def poll: String < Async =
      FindSymbol
        .search(workspaces.all, dependencies, input)
        .map(text)
        .map(found => if done(found) then found else Async.sleep(10.millis).andThen(poll))
    Async.timeout(5.seconds)(poll)

  private def indexed(name: String, snapshot: IndexSnapshot): Indexed =
    Indexed(WorkspaceName(name), Path("/repos", name), Right(snapshot))

  private def text(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString
end FindSymbolTest
