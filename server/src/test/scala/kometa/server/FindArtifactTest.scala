package kometa.server

import kometa.TestRepository.{ gitRepository, write }
import kometa.domain.{ Module, ModuleClasspath, ModuleId, ModuleName, Platform, ScalaSources, ScalaVersion }
import kometa.sbt.domain.ConnectionFailed
import kometa.sbt.{ FakeSbtServer, ignoredOnNativeMac }
import kometa.server.domain.{ FetchFailed, FindArtifactInput as Input, SbtStart }
import kyo.*
import kyo.McpHandler.ToolOutcome
import kyo.test.*

class FindArtifactTest extends Test[Any]:
  "an org prefix answers the orgs starting with it" in:
    val finder = FakeFinder(completions = completing("org.typ" -> Chunk("org.typelevel", "org.typesafe")))
    answer("org.typ", finder)
      .map: outcome =>
        assert(!outcome.isError && text(outcome) == "org.typelevel\norg.typesafe", text(outcome))

  "an org answers its names, grouped by base name with their suffixes" in:
    val names = Chunk(
      "kyo-bom",
      "kyo-cache_2.13",
      "kyo-cache_3",
      "kyo-cache_3.0.0-RC1",
      "kyo-core-opt1_3",
      "kyo-core_3",
      "kyo-core_native0.5_3",
      "kyo-core_sjs1-wasm_3",
      "kyo-core_sjs1.0-RC2_2.13",
      "kyo-core_sjs1_3",
      "kyo-plugin_2.12_1.0",
      "kyo-plugin_sbt2_3"
    )
    val expected =
      """kyo-bom
        |kyo-cache: _2.13, _3, _3.0.0-RC1
        |kyo-core-opt1: _3
        |kyo-core: _3, _native0.5_3, _sjs1-wasm_3, _sjs1.0-RC2_2.13, _sjs1_3
        |kyo-plugin: _2.12_1.0, _sbt2_3""".stripMargin
    answer("io.getkyo:", FakeFinder(completions = completing("io.getkyo:" -> names)))
      .map: outcome =>
        assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a :: name answers its latest stable version as coordinates, naming a newer pre-release" in:
    val versions = Chunk("0.18.0", "0.19.0", "1.0.0-RC1", "1.0.0-RC7")
    answer("io.getkyo::kyo-core", FakeFinder(completions = completing("io.getkyo:kyo-core_3:" -> versions)))
      .map: outcome =>
        val expected = "io.getkyo::kyo-core:0.19.0\nPre-releases also exist, newest 1.0.0-RC7."
        assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a qualifier that names no pre-release, like .Final, is stable" in:
    val versions = Chunk("4.1.0.CR7", "4.1.0.Final", "4.2.22.Final", "5.0.0.Alpha1", "5.0.0.Alpha2")
    answer("io.netty:netty-all", FakeFinder(completions = completing("io.netty:netty-all:" -> versions)))
      .map: outcome =>
        val expected = "io.netty:netty-all:4.2.22.Final\nPre-releases also exist, newest 5.0.0.Alpha2."
        assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a name answers only its latest stable version, the last listed of equal ones, without an older pre-release" in:
    val versions = Chunk("23.0-rc1", "33.7.2-android", "33.7.2-jre", "33.8.0-android", "33.8.0-jre")
    answer("com.google.guava:guava", FakeFinder(completions = completing("com.google.guava:guava:" -> versions)))
      .map: outcome =>
        assert(!outcome.isError && text(outcome) == "com.google.guava:guava:33.8.0-jre", text(outcome))

  "a name with only pre-releases says so and answers the newest" in:
    val finder = FakeFinder(completions = completing("io.getkyo:kyo-browser_3:" -> Chunk("1.0.0-RC6", "1.0.0-RC7")))
    answer("io.getkyo::kyo-browser", finder)
      .map: outcome =>
        val expected = "io.getkyo::kyo-browser:1.0.0-RC7\nNo stable version; this is the newest pre-release."
        assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a name without versions answers the names starting with it" in:
    val names = Chunk("cats-collections-core_2.13", "cats-collections-core_3", "cats-core_2.13", "cats-core_3")
    val finder =
      FakeFinder(completions = completing("org.typelevel:cats-co_3:" -> Chunk.empty, "org.typelevel:cats-co" -> names))
    answer("org.typelevel::cats-co", finder)
      .map: outcome =>
        val expected =
          """No versions of org.typelevel::cats-co. Names starting with cats-co:
          |cats-collections-core: _2.13, _3
          |cats-core: _2.13, _3""".stripMargin
        assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a listed name without versions says a repository may be unreachable" in:
    val finder = FakeFinder(completions =
      completing("io.getkyo:kyo-core_3:" -> Chunk.empty, "io.getkyo:kyo-core" -> Chunk("kyo-core-opt_3", "kyo-core_3"))
    )
    answer("io.getkyo::kyo-core", finder)
      .map: outcome =>
        val expected = "io.getkyo::kyo-core exists, but cs found no versions of it. A repository may be unreachable."
        assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a query nothing matches says so, for orgs, names and versions" in:
    val finder = FakeFinder(completions =
      completing(
        "no.such" -> Chunk.empty,
        "no.such:" -> Chunk.empty,
        "no.such:lib_3:" -> Chunk.empty,
        "no.such:lib" -> Chunk.empty
      )
    )
    Kyo
      .foreach(Chunk("no.such", "no.such:", "no.such::lib"))(query => answer(query, finder).map(query -> _))
      .map: answers =>
        val expected = answers.map: (query, _) =>
          s"Nothing published matches $query. cs also finds nothing when a repository is unreachable."
        assert(answers.forall(!_._2.isError) && answers.map(answer => text(answer._2)) == expected, answers.toString)

  "a long list is capped, saying how many more there are" in:
    val orgs = Chunk.from(1 to FindArtifact.maxLines + 2).map(number => s"org.example$number")
    answer("org.example", FakeFinder(completions = completing("org.example" -> orgs)))
      .map: outcome =>
        val expected = (orgs.take(FindArtifact.maxLines) :+ "… 2 more; give a longer query.").mkString("\n")
        assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a failing cs answers its error" in:
    val failed = FetchFailed("Couldn't find `cs`. Install Coursier and put `cs` on PATH.")
    answer("io.getkyo::kyo-core", FakeFinder(completions = _ => Result.fail(failed)))
      .map: outcome =>
        assert(outcome.isError && text(outcome) == failed.message, text(outcome))

  "a query with a version is rejected without running cs" in:
    val failed = FetchFailed("cs ran.")
    answer("org.typelevel::cats-core:2.13.0", FakeFinder(completions = _ => Result.fail(failed)))
      .map: outcome =>
        val expected = "Bad query: org.typelevel::cats-core:2.13.0. A version part isn't supported."
        assert(outcome.isError && text(outcome).startsWith(expected), text(outcome))

  "a :: name with a Scala 2.13 module answers its _2.13 artifact's versions, from saved data" in:
    val finder = FakeFinder(completions = completing("org.typelevel:cats-core_2.13:" -> Chunk("2.13.0")))
    val input = Input("org.typelevel::cats-core", module = Present("core"))
    inWorkspace(input, finder, Chunk(classpath("core", Platform.Jvm)), Chunk(sources("core", "2.13.16")))
      .map: outcome =>
        assert(!outcome.isError && text(outcome) == "org.typelevel:cats-core_2.13:2.13.0", text(outcome))

  "a :: name with a Native module answers the _native variant its classpath uses, not the newest published" in:
    val finder = FakeFinder(completions = completing("io.getkyo:kyo-core_native0.4_3:" -> Chunk("0.16.2")))
    val input = Input("io.getkyo::kyo-core", module = Present("coreNative"))
    val nativelib = jar("org.scala-native", "nativelib_native0.4_3", "0.4.17")
    inWorkspace(
      input,
      finder,
      Chunk(classpath("coreNative", Platform.Native, jar("org.scala-lang", "scala3-library_3", "3.7.1"), nativelib)),
      Chunk(sources("coreNative", "3.7.1"))
    ).map: outcome =>
      assert(!outcome.isError && text(outcome) == "io.getkyo:kyo-core_native0.4_3:0.16.2", text(outcome))

  "a :: name with a Native module without _native jars answers its newest published variant for its Scala version" in:
    val names = Chunk(
      "kyo-core-opt_native0.6_3",
      "kyo-core_3",
      "kyo-core_native0.4_3",
      "kyo-core_native0.5_2.13",
      "kyo-core_native0.5_3",
      "kyo-core_sjs1_3"
    )
    val finder = FakeFinder(completions =
      completing("io.getkyo:kyo-core" -> names, "io.getkyo:kyo-core_native0.5_3:" -> Chunk("0.19.0"))
    )
    val input = Input("io.getkyo::kyo-core", module = Present("coreNative"))
    inWorkspace(input, finder, Chunk(classpath("coreNative", Platform.Native)), Chunk(sources("coreNative", "3.7.1")))
      .map: outcome =>
        assert(!outcome.isError && text(outcome) == "io.getkyo:kyo-core_native0.5_3:0.19.0", text(outcome))

  "a :: name with the sbt 1 build module answers its _2.12_1.0 plugin's versions, asking sbt".ignoredOnNativeMac in:
    val sbtBuild =
      """{"id":{"uri":"file:/work/#work-build"},"displayName":"work-build","tags":[],"languageIds":["scala"],
        |"dependencies":[],"capabilities":{},"dataKind":"sbt",
        |"data":{"scalaBuildTarget":{"scalaVersion":"2.12.21","platform":1}}}""".stripMargin
    val targets = FakeSbtServer.answer(s"""{"targets":[$sbtBuild]}""")
    val plugin = "com.github.sbt:sbt-ci-release_2.12_1.0"
    val finder = FakeFinder(completions = completing(s"$plugin:" -> Chunk("1.11.2")))
    val input = Input("com.github.sbt::sbt-ci-release", module = Present("work-build"))
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- write(repository, "project/build.properties", "sbt.version=1.12.0\n")
      _ <- FakeSbtServer.init(repository, Map("bspWorkspaceBuildTargets" -> targets))
      outcome <- inRepository(repository, input, finder, Chunk.empty, Chunk.empty, start = _ => Kyo.unit)
    yield assert(!outcome.isError && text(outcome) == s"$plugin:1.11.2", text(outcome))

  "a :: name with a module the saved data lacks takes its Scala version from sbt".ignoredOnNativeMac in:
    val core =
      """{"id":{"uri":"file:/work/#core/Compile"},"displayName":"core","tags":[],"languageIds":["scala"],
        |"dependencies":[],"capabilities":{},"dataKind":"scala",
        |"data":{"scalaVersion":"2.13.16","platform":1}}""".stripMargin
    val commands = Map(
      "bspWorkspaceBuildTargets" -> FakeSbtServer.answer(s"""{"targets":[$core]}"""),
      "bspBuildTargetSources file:/work/#core/Compile" ->
        FakeSbtServer.answer("""{"items":[{"target":{"uri":"file:/work/#core/Compile"},"sources":[]}]}""")
    )
    val finder = FakeFinder(completions = completing("org.typelevel:cats-core_2.13:" -> Chunk("2.13.0")))
    val input = Input("org.typelevel::cats-core", module = Present("core"))
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- FakeSbtServer.init(repository, commands)
      outcome <- inRepository(repository, input, finder, Chunk.empty, Chunk.empty, start = _ => Kyo.unit)
    yield assert(!outcome.isError && text(outcome) == "org.typelevel:cats-core_2.13:2.13.0", text(outcome))

  "a module sbt lists but the loaded build sources lack suggests reload-build".ignoredOnNativeMac in:
    def target(name: String): String =
      s"""{"id":{"uri":"file:/work/#$name/Compile"},"displayName":"$name","tags":[],"languageIds":["scala"],
         |"dependencies":[],"capabilities":{},"dataKind":"scala",
         |"data":{"scalaVersion":"3.7.1","platform":1}}""".stripMargin
    val commands = Map(
      "bspWorkspaceBuildTargets" -> FakeSbtServer.answer(s"""{"targets":[${target("core")},${target("extra")}]}"""),
      "bspBuildTargetSources file:/work/#core/Compile file:/work/#extra/Compile" ->
        FakeSbtServer.answer("""{"items":[{"target":{"uri":"file:/work/#core/Compile"},"sources":[]}]}""")
    )
    val input = Input("org.typelevel::cats-core", module = Present("extra"))
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- FakeSbtServer.init(repository, commands)
      outcome <- inRepository(repository, input, FakeFinder(), Chunk.empty, Chunk.empty, start = _ => Kyo.unit)
    yield assert(outcome.isError && text(outcome).contains("reload-build"), text(outcome))

  "a name answers the versions the modules use, in any suffix variant, without starting sbt" in:
    val classpaths = Chunk(
      classpath(
        "core",
        Platform.Jvm,
        jar("io.getkyo", "kyo-core_3", "0.18.0"),
        jar("io.getkyo", "kyo-data_3", "0.18.0")
      ),
      classpath("core-test", Platform.Jvm, jar("io.getkyo", "kyo-core_3", "0.18.0")),
      classpath("coreNative", Platform.Native, jar("io.getkyo", "kyo-core_native0.5_3", "0.17.0")),
      classpath("other", Platform.Jvm, jar("org.example", "kyo-core_3", "9.9.9"))
    )
    val finder = FakeFinder(completions = completing("io.getkyo:kyo-core_3:" -> Chunk("0.19.0")))
    for
      repository <- Path.run(Path.tempDir("kometa-workspace"))
      started <- AtomicBoolean.init
      outcome <- inRepository(
        repository,
        Input("io.getkyo::kyo-core"),
        finder,
        classpaths,
        sources = Chunk.empty,
        start = _ => started.set(true)
      )
      sbtStarted <- started.get
    yield
      val workspace = repository.name.getOrElse("")
      val expected =
        s"""io.getkyo::kyo-core:0.19.0
           |In use:
           |  io.getkyo:kyo-core_3:0.18.0 in $workspace: core, core-test
           |  io.getkyo:kyo-core_native0.5_3:0.17.0 in $workspace: coreNative""".stripMargin
      assert(
        !outcome.isError && text(outcome) == expected && !sbtStarted,
        s"${text(outcome)}\nsbt started: $sbtStarted"
      )
    end for

  /** find-artifact's answer to `query` without workspace data. */
  private def answer(query: String, finder: FakeFinder)(using
      Frame
  ): ToolOutcome < (Async & Scope & Abort[FileSystemException]) =
    inWorkspace(Input(query), finder, classpaths = Chunk.empty, sources = Chunk.empty)

  /** find-artifact's answer to `input` in a workspace whose last load and fetch saved `sources` and `classpaths`.
    * Starting its sbt fails the call.
    */
  private def inWorkspace(
      input: Input,
      finder: FakeFinder,
      classpaths: Chunk[ModuleClasspath],
      sources: Chunk[ScalaSources],
      start: Workspaces.Start = _ => Abort.fail(ConnectionFailed("sbt started."))
  )(using Frame): ToolOutcome < (Async & Scope & Abort[FileSystemException]) =
    Path.run(Path.tempDir("kometa-workspace")).map(inRepository(_, input, finder, classpaths, sources, start))

  /** Like `inWorkspace`, in `repository`. */
  private def inRepository(
      repository: Path,
      input: Input,
      finder: FakeFinder,
      classpaths: Chunk[ModuleClasspath],
      sources: Chunk[ScalaSources],
      start: Workspaces.Start
  )(using Frame): ToolOutcome < (Async & Scope & Abort[FileSystemException]) =
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      _ <- SavedJars.writeClasspaths(cache, repository, classpaths)
      _ <- SavedJars.writeSources(cache, repository, sources)
      dependencies <- DependencyIndex.init(cache)
      workspaces <- Workspaces.init(
        Chunk(repository),
        dependencies,
        cache,
        SbtStart.OnFirstCall,
        start,
        shutdown = _ => Kyo.unit
      )
      outcome <- FindArtifact.answer(input, workspaces, finder)
    yield outcome

  /** Module `name` of `platform`, compiling against `jars`. */
  private def classpath(name: String, platform: Platform, jars: Path*): ModuleClasspath =
    val module = Module(moduleId(name), ModuleName(name), name, platform, isSbtBuild = false, isTest = false)
    ModuleClasspath(module, Path(s"/work/$name/classes"), Chunk.from(jars))

  /** `org`'s `artifact` jar at `version`, in Coursier's cache layout. */
  private def jar(org: String, artifact: String, version: String): Path =
    Path(s"/cache/https/repo1.maven.org/maven2/${org.replace('.', '/')}/$artifact/$version/$artifact-$version.jar")

  private def sources(module: String, scalaVersion: String): ScalaSources =
    ScalaSources(moduleId(module), ScalaVersion(scalaVersion), entries = Chunk.empty)

  private def moduleId(name: String): ModuleId = ModuleId(s"file:/work/#$name/Compile")

  /** Completes each prefix with its lines; any other prefix fails. */
  private def completing(answers: (String, Chunk[String])*): String => Result[FetchFailed, Chunk[String]] =
    prefix => answers.toMap.get(prefix).fold(Result.fail(FetchFailed(s"Unexpected prefix $prefix.")))(Result.succeed(_))

  private def text(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString
end FindArtifactTest
