package kometa.server

import kometa.domain.{
  Artifact,
  Definition,
  DefinitionName,
  IndexSnapshot,
  JarEntry,
  Kind,
  LineRange,
  Location,
  Module,
  ModuleClasspath,
  ModuleId,
  ModuleName,
  ParseError,
  Platform,
  Signature,
  SourceLine,
  SourcesJar,
  Version
}
import kometa.scala3.Scala3Language
import kometa.server.domain.{ Coordinates, DependencyMatches, FetchFailed, Indexed, InspectInput, WorkspaceName }
import kyo.*
import kyo.McpHandler.ToolOutcome
import kyo.test.*

class InspectTest extends Test[Any]:
  private val source = Path("server/src/test/scala/kometa/server/fixture/Inspected.scala")

  /** `fixture/Inspected.scala`, as the index outlines it. */
  private val fixtureText =
    """package kometa.server.fixture
      |
      |/** Read from its `.tasty` file by `InspectTest`. */
      |trait Named:
      |  def name: String
      |  def greeting: String = s"Hi $name"
      |
      |class Inspected(val size: Int) extends Named:
      |  def this(text: String) = this(text.length)
      |  def name: String = hidden
      |  def twice = size * 2
      |  def add(value: Int): Int = size + value
      |  def add(value: String): Int = size + value.length
      |  @deprecated("use add", "1.0") def plus(value: Int): Int = add(value)
      |  private val hidden = "inspected"
      |
      |object Inspected:
      |  def empty: Inspected = Inspected(0)
      |
      |/** Has compiler-generated members. */
      |final case class Entry(key: String)
      |
      |trait Parent:
      |  object Nested
      |
      |class Child extends Parent
      |""".stripMargin

  private val noDependencies = DependencyMatches(Chunk.empty, pending = 0)

  private val inheritedGreeting =
    """kometa.server.fixture.Inspected.greeting from .tasty, module server-test.
      |class Inspected extends Object, Named  // /repos/kometa/server/src/test/scala/kometa/server/fixture/Inspected.scala:8
      |  Inherited from kometa.server.fixture.Named  // /repos/kometa/server/src/test/scala/kometa/server/fixture/Inspected.scala:4
      |    def greeting: String  // line 6""".stripMargin

  "a compiled class shows its and its companion's members, then what it inherits, from .tasty" in:
    for
      definitions <- fixture
      classes <- testPath("KOMETA_SERVER_TEST_CLASSES")
      outcome <- Inspect.reply(
        Chunk(searched(definitions, Chunk(classpath(classes, Chunk(classes))))),
        noDependencies,
        InspectInput("Inspected")
      )
    yield
      val expected =
        """kometa.server.fixture.Inspected from .tasty, module server-test.
          |class Inspected extends Object, Named  // /repos/kometa/server/src/test/scala/kometa/server/fixture/Inspected.scala:8
          |  Constructors:
          |    def this(size: Int)  // line 8
          |    def this(text: String)  // line 9
          |  Members:
          |    val size: Int  // line 8
          |    def name: String  // line 10
          |    def twice: Int  // line 11
          |    def add(value: Int): Int  // line 12
          |    def add(value: String): Int  // line 13
          |    @deprecated def plus(value: Int): Int  // line 14
          |  Inherited from kometa.server.fixture.Named  // /repos/kometa/server/src/test/scala/kometa/server/fixture/Inspected.scala:4
          |    def greeting: String  // line 6
          |object Inspected extends Object  // /repos/kometa/server/src/test/scala/kometa/server/fixture/Inspected.scala:17
          |  Members:
          |    def empty: Inspected  // line 18""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a member shows every overload under its owner" in:
    compiledFixture("Inspected.add").map: outcome =>
      val expected =
        """kometa.server.fixture.Inspected.add from .tasty, module server-test.
          |class Inspected extends Object, Named  // /repos/kometa/server/src/test/scala/kometa/server/fixture/Inspected.scala:8
          |  Members:
          |    def add(value: Int): Int  // line 12
          |    def add(value: String): Int  // line 13""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "an inherited member shows under the ancestor declaring it" in:
    compiledFixture("Inspected.greeting").map: outcome =>
      assert(!outcome.isError && text(outcome) == inheritedGreeting, text(outcome))

  "a companion's member shows under the object" in:
    compiledFixture("Inspected.empty").map: outcome =>
      val expected =
        """kometa.server.fixture.Inspected.empty from .tasty, module server-test.
          |object Inspected extends Object  // /repos/kometa/server/src/test/scala/kometa/server/fixture/Inspected.scala:17
          |  Members:
          |    def empty: Inspected  // line 18""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a compiler-generated member shows when asked for" in:
    compiledFixture("Entry.copy").map: outcome =>
      val expected =
        """kometa.server.fixture.Entry.copy from .tasty, module server-test.
          |final case class Entry extends Object, Product, Serializable  // /repos/kometa/server/src/test/scala/kometa/server/fixture/Inspected.scala:21
          |  Members:
          |    def copy(key: String = ...): Entry  // line 21""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a private member shows when asked for" in:
    compiledFixture("Inspected.hidden").map: outcome =>
      val expected =
        """kometa.server.fixture.Inspected.hidden from .tasty, module server-test.
          |class Inspected extends Object, Named  // /repos/kometa/server/src/test/scala/kometa/server/fixture/Inspected.scala:8
          |  Members:
          |    private val hidden: String  // line 15""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a class is read as the module compiling it, not one compiling against it" in:
    for
      definitions <- fixture
      classes <- testPath("KOMETA_SERVER_TEST_CLASSES")
      dependent = ModuleClasspath(
        Module(ModuleId("app"), ModuleName("app"), "app", Platform.Jvm, isSbtBuild = false, isTest = false),
        Path("/repos/kometa/app/classes"),
        Chunk(classes)
      )
      outcome <- Inspect.reply(
        Chunk(searched(definitions, Chunk(dependent, classpath(classes, Chunk(classes))))),
        noDependencies,
        InspectInput("Inspected.name")
      )
    yield
      val header = text(outcome).linesIterator.next()
      assert(header == "kometa.server.fixture.Inspected.name from .tasty, module server-test.", text(outcome))

  "an inherited object matches its name without the trailing $" in:
    compiledFixture("Child.Nested").map: outcome =>
      val expected =
        """kometa.server.fixture.Child.Nested from .tasty, module server-test.
          |class Child extends Object, Parent  // /repos/kometa/server/src/test/scala/kometa/server/fixture/Inspected.scala:26
          |  Inherited from kometa.server.fixture.Parent  // /repos/kometa/server/src/test/scala/kometa/server/fixture/Inspected.scala:23
          |    object Nested extends Object  // line 24""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "the limit doesn't cut a member's matches" in:
    compiledFixture("Inspected.greeting", limit = 0).map: outcome =>
      assert(!outcome.isError && text(outcome) == inheritedGreeting, text(outcome))

  "an opaque type's member is its companion's extension" in:
    inKyoData("kyo.Maybe.map", Chunk(("kyo.Maybe", Kind.Type), ("kyo.Maybe", Kind.Object))).map: outcome =>
      val lines = text(outcome).linesIterator.toList
      assert(
        !outcome.isError && lines.head == "kyo.Maybe.map from .tasty, module server-test." &&
          lines(1).startsWith("opaque type Maybe[+A]") && lines(2) == "  Members:" &&
          lines.drop(3).nonEmpty &&
          lines.drop(3).forall(line => line.startsWith("    extension ") && line.contains(" def map[")),
        text(outcome)
      )

  "a nested type is inspected whole, not as its owner's member" in:
    inKyoData("kyo.Chunk.Indexed", Chunk(("kyo.Chunk", Kind.Class), ("kyo.Chunk.Indexed", Kind.Class))).map: outcome =>
      val lines = text(outcome).linesIterator.toList
      assert(
        !outcome.isError && lines.head == "kyo.Chunk.Indexed from .tasty, module server-test." &&
          lines(1).startsWith("sealed abstract class Indexed[A]") && lines.exists(_.startsWith("object Indexed")),
        text(outcome)
      )

  "a member the owner lacks is an error naming close ones" in:
    compiledFixture("Inspected.ad").map: outcome =>
      val expected = """kometa.server.fixture.Inspected has no member named "ad". Close names: add."""
      assert(outcome.isError && text(outcome) == expected, text(outcome))

  "a name that is neither a type nor a type's member is an error" in:
    compiledFixture("Missing.add").map: outcome =>
      val expected = """No class, trait, object, enum or type, nor a member of one, is named "Missing.add"."""
      assert(outcome.isError && text(outcome) == expected, text(outcome))

  "a name ending in a dot is an error" in:
    compiledFixture("Inspected.").map: outcome =>
      val expected = """No class, trait, object, enum or type, nor a member of one, is named "Inspected."."""
      assert(outcome.isError && text(outcome) == expected, text(outcome))

  "a class defined in several files is located in the one its .tasty file was compiled from" in:
    for
      copies <- Scala3Language.outline(Path("other/Inspected.scala"), fixtureText)
      definitions <- fixture
      classes <- testPath("KOMETA_SERVER_TEST_CLASSES")
      outcome <- Inspect.reply(
        Chunk(searched(copies ++ definitions, Chunk(classpath(classes, Chunk(classes))))),
        noDependencies,
        InspectInput("kometa.server.fixture.Inspected")
      )
    yield
      val located = text(outcome).linesIterator.filter(_.contains("  // /")).toList
      assert(
        located.nonEmpty && located.forall(_.contains(s"/repos/kometa/$source:")),
        text(outcome)
      )

  "an uncompiled class defined in several files shows each file's definitions" in:
    for
      copies <- Scala3Language.outline(Path("other/Inspected.scala"), fixtureText)
      definitions <- fixture
      outcome <- Inspect.reply(
        Chunk(searched(copies ++ definitions, Chunk(classpath(Path("/repos/kometa/missing"), Chunk.empty)))),
        noDependencies,
        InspectInput("kometa.server.fixture.Inspected", module = Present("server-test"))
      )
    yield
      val lines = text(outcome).linesIterator.toList
      val owners = lines.filter(line => line.startsWith("class ") || line.startsWith("object "))
      assert(
        lines.head.contains("Retry without the module filter.") &&
          owners.map(_.split("  // ").last) == List(
            "/repos/kometa/other/Inspected.scala:8",
            "/repos/kometa/other/Inspected.scala:17",
            s"/repos/kometa/$source:8",
            s"/repos/kometa/$source:17"
          ),
        text(outcome)
      )

  "the inherited members stop at the limit, naming how many more" in:
    for
      definitions <- fixture
      classes <- testPath("KOMETA_SERVER_TEST_CLASSES")
      outcome <- Inspect.reply(
        Chunk(searched(definitions, Chunk(classpath(classes, Chunk(classes))))),
        noDependencies,
        InspectInput("kometa.server.fixture.Inspected", limit = 0)
      )
    yield
      val lines = text(outcome).linesIterator.toList
      val inherited = lines.dropWhile(!_.startsWith("  Inherited from")).take(2)
      assert(
        inherited == List(
          "  Inherited from kometa.server.fixture.Named  // /repos/kometa/server/src/test/scala/kometa/server/fixture/Inspected.scala:4",
          "    … 1 more, raise limit"
        ),
        text(outcome)
      )

  "an uncompiled class shows the definitions in its sources, what's missing and how to get the rest" in:
    uncompiledFixture("Inspected").map: outcome =>
      val path = s"/repos/kometa/$source"
      val expected =
        s"""kometa.server.fixture.Inspected from sources: no module's classpath holds its .tasty file yet. Missing: inherited members and inferred types. Compile the module holding $path, then call inspect again.
           |class Inspected(val size: Int) extends Named  // $path:8
           |  Constructors:
           |    def this(text: String)  // line 9
           |  Members:
           |    val size: Int  // line 8
           |    def name: String  // line 10
           |    def twice  // line 11
           |    def add(value: Int): Int  // line 12
           |    def add(value: String): Int  // line 13
           |    def plus(value: Int): Int  // line 14
           |object Inspected  // $path:17
           |  Members:
           |    def empty: Inspected  // line 18""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a member outside the selected module suggests dropping the module filter" in:
    for
      definitions <- fixture
      classes <- testPath("KOMETA_SERVER_TEST_CLASSES")
      testModule = classpath(classes, Chunk(classes))
      mainModule = Module(
        ModuleId("server"),
        ModuleName("server"),
        "server",
        Platform.Jvm,
        isSbtBuild = false,
        isTest = false
      )
      mainClasspath = ModuleClasspath(mainModule, Path("/repos/kometa/main-classes"), Chunk.empty)
      indexed = Chunk(searched(definitions, Chunk(mainClasspath, testModule)))
      filtered <- Inspect.reply(indexed, noDependencies, InspectInput("Inspected.name", module = Present("server")))
      unfiltered <- Inspect.reply(indexed, noDependencies, InspectInput("Inspected.name"))
    yield
      val header = text(filtered).linesIterator.next()
      assert(
        !filtered.isError && header.contains("module server's classpath doesn't hold its .tasty file.") &&
          header.contains("Retry without the module filter.") && !header.contains("Compile module server") &&
          text(unfiltered).startsWith("kometa.server.fixture.Inspected.name from .tasty, module server-test."),
        s"${text(filtered)}\n${text(unfiltered)}"
      )

  "an uncompiled class's member shows every overload from sources" in:
    uncompiledFixture("Inspected.add").map: outcome =>
      val path = s"/repos/kometa/$source"
      val expected =
        s"""kometa.server.fixture.Inspected.add from sources: no module's classpath holds its .tasty file yet. Missing: inherited members and inferred types. Compile the module holding $path, then call inspect again.
           |class Inspected(val size: Int) extends Named  // $path:8
           |  Members:
           |    def add(value: Int): Int  // line 12
           |    def add(value: String): Int  // line 13""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "an uncompiled class's constructor field is a member from sources" in:
    uncompiledFixture("Inspected.size").map: outcome =>
      val path = s"/repos/kometa/$source"
      val expected =
        s"""kometa.server.fixture.Inspected.size from sources: no module's classpath holds its .tasty file yet. Missing: inherited members and inferred types. Compile the module holding $path, then call inspect again.
           |class Inspected(val size: Int) extends Named  // $path:8
           |  Members:
           |    val size: Int  // line 8""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "an uncompiled class's private member shows from sources when asked for" in:
    uncompiledFixture("Inspected.hidden").map: outcome =>
      val path = s"/repos/kometa/$source"
      val expected =
        s"""kometa.server.fixture.Inspected.hidden from sources: no module's classpath holds its .tasty file yet. Missing: inherited members and inferred types. Compile the module holding $path, then call inspect again.
           |class Inspected(val size: Int) extends Named  // $path:8
           |  Members:
           |    private val hidden  // line 15""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a member an uncompiled class doesn't declare is an error naming close ones and how to get the rest" in:
    uncompiledFixture("Inspected.ad").map: outcome =>
      val path = s"/repos/kometa/$source"
      val expected =
        s"""kometa.server.fixture.Inspected declares no member named "ad". Close names: add.
           |Searched sources only: no module's classpath holds its .tasty file yet. Missing: inherited members and inferred types. Compile the module holding $path, then call inspect again.""".stripMargin
      assert(outcome.isError && text(outcome) == expected, text(outcome))

  "before the build's classpaths load, the answer comes from sources" in:
    fixture.map: definitions =>
      Inspect
        .reply(Chunk(searched(definitions, classpaths = Chunk.empty)), noDependencies, InspectInput("Inspected"))
        .map: outcome =>
          val first = text(outcome).linesIterator.next()
          assert(
            first.startsWith(
              "kometa.server.fixture.Inspected from sources: the build's classpaths aren't loaded yet. Missing: inherited members and inferred types. Compile the module holding"
            ),
            text(outcome)
          )

  "a simple name of several definitions lists them" in:
    val other = definition("kometa.other.Inspected", Kind.Trait, line = 3)
    fixture.map: definitions =>
      Inspect
        .reply(
          Chunk(searched(definitions :+ other, classpaths = Chunk.empty)),
          noDependencies,
          InspectInput("Inspected")
        )
        .map: outcome =>
          val path = s"/repos/kometa/$source"
          val expected =
            s""""Inspected" names several definitions; call inspect with a full name:
               |class  kometa.server.fixture.Inspected  $path:8
               |object  kometa.server.fixture.Inspected  $path:17
               |trait  kometa.other.Inspected  $path:3""".stripMargin
          assert(outcome.isError && text(outcome) == expected, text(outcome))

  "an unknown module is an error naming the known ones" in:
    for
      definitions <- fixture
      classes <- testPath("KOMETA_SERVER_TEST_CLASSES")
      outcome <- Inspect.reply(
        Chunk(searched(definitions, Chunk(classpath(classes, Chunk(classes))))),
        noDependencies,
        InspectInput("Inspected", module = Present("nope"))
      )
    yield assert(outcome.isError && text(outcome) == "Unknown module: nope. Known: server-test.", text(outcome))

  "a dependency's class is read from its jar and located in its sources jar" in:
    for
      kyoData <- testPath("KOMETA_KYO_DATA_JAR")
      outcome <-
        val sourcesJar = Path(s"${kyoData.toString.stripSuffix(".jar")}-sources.jar")
        val chunk = Definition(
          DefinitionName("kyo.Chunk"),
          Kind.Class,
          Location.Dependency(sourcesJar, Artifact("kyo-data_3"), Present(Version("1.0")), JarEntry("kyo/Chunk.scala")),
          SourceLine(1),
          LineRange(SourceLine(1), SourceLine(1)),
          Signature("sealed abstract class Chunk[+A]")
        )
        Inspect.reply(
          Chunk(searched(Chunk.empty, Chunk(classpath(Path("/repos/kometa/classes"), Chunk(kyoData))))),
          DependencyMatches(Chunk(chunk), pending = 2),
          InspectInput("kyo.Chunk")
        )
    yield
      val lines = text(outcome).linesIterator.toList
      assert(
        lines.head == "kyo.Chunk from .tasty, module server-test." &&
          lines(1).startsWith("sealed abstract class Chunk[+A]") &&
          lines(1).contains("  // kyo-data_3:1.0 kyo/Chunk.scala:") &&
          lines.exists(_.startsWith("object Chunk")) &&
          lines.exists(_.contains("def from[A](source: Maybe[A]): Chunk[A]")) &&
          lines.last == "2 jars still indexing.",
        text(outcome)
      )

  "an artifact's type is read whole from its jar's .tasty file" in:
    for
      (kyoData, sources) <- kyoDataSources
      outcome <- inArtifact(
        Result.succeed(Present(sources)),
        _ => Result.succeed(Chunk(kyoData)),
        InspectInput("kyo.Chunk")
      )
    yield
      val lines = text(outcome).linesIterator.toList
      assert(
        !outcome.isError && lines.head == "kyo.Chunk from .tasty." &&
          lines(1).startsWith("sealed abstract class Chunk[+A]") &&
          lines(1).contains("  // kyo-data_3:1.0 kyo/Chunk.scala:") &&
          lines.exists(_.startsWith("object Chunk")) &&
          lines.exists(_.contains("def from[A](source: Maybe[A]): Chunk[A]")),
        text(outcome)
      )

  "an artifact's inherited member is read from its jar's .tasty file" in:
    for
      (kyoData, sources) <- kyoDataSources
      outcome <- inArtifact(
        Result.succeed(Present(sources)),
        _ => Result.succeed(Chunk(kyoData)),
        InspectInput("kyo.Chunk.Indexed.flattenChunk")
      )
    yield
      val lines = text(outcome).linesIterator.toList
      assert(
        !outcome.isError && lines.head == "kyo.Chunk.Indexed.flattenChunk from .tasty." &&
          lines(1).startsWith("sealed abstract class Indexed[A] extends Chunk[A]") &&
          lines(2).startsWith("  Inherited from kyo.Chunk  // kyo-data_3:1.0 kyo/Chunk.scala:") &&
          lines(3).startsWith("    final def flattenChunk[B](using ev: A <:< Chunk[B]): Chunk[B]"),
        text(outcome)
      )

  "an artifact whose jar has no .tasty file is answered from its sources jar" in:
    for
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      sources = SourcesJar(folder / "thing_2.13-1.0-sources.jar", Artifact("thing_2.13"), Present(Version("1.0")))
      binary = folder / "thing_2.13-1.0.jar"
      _ <- TestJar.write(sources.path, "thing/Thing.scala" -> thingText)
      _ <- TestJar.write(binary, "thing/Thing.class" -> "")
      outcome <- inArtifact(Result.succeed(Present(sources)), _ => Result.succeed(Chunk(binary)), InspectInput("Thing"))
    yield
      val expected =
        """thing.Thing from sources: its jar holds no .tasty file, as Java and Scala 2 jars have none. Missing: inherited members and inferred types. There's no fuller answer.
          |class Thing  // thing_2.13:1.0 thing/Thing.scala:3
          |  Members:
          |    def name: String  // line 4""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "an artifact with a module or workspaces is an error" in:
    val notFetched = Result.fail(FetchFailed("cs ran"))
    inArtifact(
      notFetched,
      _ => notFetched,
      InspectInput("Thing", module = Present("core"), workspaces = Chunk("kometa"))
    )
      .map: outcome =>
        val expected = "artifact can't be combined with module or workspaces."
        assert(outcome.isError && text(outcome) == expected, text(outcome))

  "an artifact without a version reads .tasty from jars at its sources jar's version" in:
    for
      (kyoData, sources) <- kyoDataSources
      jars = (coordinates: Coordinates) =>
        if coordinates.value == "org.example::thing:1.0" then Result.succeed(Chunk(kyoData))
        else Result.fail(FetchFailed(s"Fetched ${coordinates.value}"))
      outcome <- inArtifact(Result.succeed(Present(sources)), jars, InspectInput("kyo.Chunk"), "org.example::thing")
    yield assert(!outcome.isError && text(outcome).startsWith("kyo.Chunk from .tasty.\n"), text(outcome))

  "an artifact's unmatched or ambiguous name fetches no jars" in:
    val unfetched = (_: Coordinates) => Result.panic(AssertionError("Fetched jars."))
    for
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      sources = SourcesJar(folder / "thing_3-1.0-sources.jar", Artifact("thing_3"), Present(Version("1.0")))
      _ <- TestJar.write(
        sources.path,
        "a/Thing.scala" -> "package a\n\nclass Thing\n",
        "b/Thing.scala" -> "package b\n\nclass Thing\n"
      )
      unmatched <- inArtifact(Result.succeed(Present(sources)), unfetched, InspectInput("Other"))
      ambiguous <- inArtifact(Result.succeed(Present(sources)), unfetched, InspectInput("Thing"))
    yield assert(
      unmatched.isError && text(unmatched).startsWith("No class") &&
        ambiguous.isError && text(ambiguous).startsWith("\"Thing\" names several definitions"),
      s"${text(unmatched)}\n${text(ambiguous)}"
    )
    end for

  "a failed fetch of an artifact's jars answers from its sources jar with cs's message" in:
    for
      (_, sources) <- kyoDataSources
      failed = FetchFailed("Resolution error: Error downloading org.example:thing_3:1.0")
      outcome <- inArtifact(Result.succeed(Present(sources)), _ => Result.fail(failed), InspectInput("kyo.Chunk"))
    yield
      val expected =
        """kyo.Chunk from sources: its jars could not be fetched: Resolution error: Error downloading org.example:thing_3:1.0. Missing: inherited members and inferred types.
          |sealed abstract class Chunk[+A]  // kyo-data_3:1.0 kyo/Chunk.scala:3
          |object Chunk  // kyo-data_3:1.0 kyo/Chunk.scala:5
          |  Members:
          |    sealed abstract class Indexed[A] extends Chunk[A]  // line 6""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  private val thingText =
    """package thing
      |
      |class Thing {
      |  def name: String = "thing"
      |}
      |""".stripMargin

  /** A copy of kyo-data's jar, and a sources jar beside it declaring `kyo.Chunk` and `kyo.Chunk.Indexed`. */
  private def kyoDataSources(using
      Frame,
      AssertScope
  ): (Path, SourcesJar) < (Sync & Scope & Abort[FileSystemException]) =
    for
      kyoData <- testPath("KOMETA_KYO_DATA_JAR")
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      name = kyoData.name.getOrElse("kyo-data.jar")
      _ <- Path.run(kyoData.copy(folder / name))
      sources =
        SourcesJar(folder / s"${name.stripSuffix(".jar")}-sources.jar", Artifact("kyo-data_3"), Present(Version("1.0")))
      chunkText =
        """package kyo
          |
          |sealed abstract class Chunk[+A]
          |
          |object Chunk:
          |  sealed abstract class Indexed[A] extends Chunk[A]
          |""".stripMargin
      _ <- TestJar.write(sources.path, "kyo/Chunk.scala" -> chunkText)
    yield (folder / name, sources)

  /** inspect's answer for `artifact`, whose sources jar fetches as `sources` and jars as `jars` gives. */
  private def inArtifact(
      sources: Result[FetchFailed, Maybe[SourcesJar]],
      jars: Coordinates => Result[FetchFailed, Chunk[Path]],
      input: InspectInput,
      artifact: String = "org.example::thing:1.0"
  )(using Frame): ToolOutcome < (Async & Scope & Abort[FileSystemException]) =
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      dependencies <- DependencyIndex.init(cache)
      outcome <- Inspect.inArtifact(artifact, FakeFetcher(sources, jars), dependencies, input)
    yield outcome

  private def fixture(using Frame): Chunk[Definition] < Abort[ParseError] = Scala3Language.outline(source, fixtureText)

  /** Inspects `name` in the fixture, with no module's classpath holding its `.tasty` files. */
  private def uncompiledFixture(name: String)(using Frame): ToolOutcome < (Sync & Abort[ParseError]) =
    fixture.map: definitions =>
      Inspect.reply(
        Chunk(searched(definitions, Chunk(classpath(Path("/repos/kometa/missing"), Chunk.empty)))),
        noDependencies,
        InspectInput(name)
      )

  /** Inspects `name` in the compiled fixture. */
  private def compiledFixture(name: String, limit: Int = 30)(using
      Frame,
      AssertScope
  ): ToolOutcome < (Sync & Abort[ParseError]) =
    for
      definitions <- fixture
      classes <- testPath("KOMETA_SERVER_TEST_CLASSES")
      outcome <- Inspect.reply(
        Chunk(searched(definitions, Chunk(classpath(classes, Chunk(classes))))),
        noDependencies,
        InspectInput(name, limit = limit)
      )
    yield outcome

  /** Inspects `name` in kyo-data's jar, among `declared` names and kinds from its sources jar. */
  private def inKyoData(name: String, declared: Chunk[(String, Kind)])(using
      Frame,
      AssertScope
  ): ToolOutcome < Sync =
    testPath("KOMETA_KYO_DATA_JAR").map: kyoData =>
      val definitions = declared.map: (declaredName, kind) =>
        val entry = JarEntry(s"kyo/${declaredName.split('.')(1)}.scala")
        val location =
          Location.Dependency(
            Path(s"${kyoData.toString.stripSuffix(".jar")}-sources.jar"),
            Artifact("kyo-data_3"),
            Present(Version("1.0")),
            entry
          )
        Definition(
          DefinitionName(declaredName),
          kind,
          location,
          SourceLine(1),
          LineRange(SourceLine(1), SourceLine(1)),
          Signature(declaredName)
        )
      Inspect.reply(
        Chunk(searched(Chunk.empty, Chunk(classpath(Path("/repos/kometa/classes"), Chunk(kyoData))))),
        DependencyMatches(definitions, pending = 0),
        InspectInput(name)
      )

  private def definition(name: String, kind: Kind, line: Int): Definition =
    val lines = LineRange(SourceLine(line), SourceLine(line))
    Definition(
      DefinitionName(name),
      kind,
      Location.Workspace(source),
      SourceLine(line),
      lines,
      Signature(s"trait $name")
    )

  private def searched(definitions: Chunk[Definition], classpaths: Chunk[ModuleClasspath]): Inspect.Searched =
    val snapshot = IndexSnapshot(definitions, failedFiles = Chunk.empty)
    Inspect.Searched(Indexed(WorkspaceName("kometa"), Path("/repos/kometa"), Right(snapshot)), classpaths)

  private def classpath(classFolder: Path, entries: Chunk[Path]): ModuleClasspath =
    val module =
      Module(
        ModuleId("server-test"),
        ModuleName("server-test"),
        "server",
        Platform.Jvm,
        isSbtBuild = false,
        isTest = true
      )
    ModuleClasspath(module, classFolder, entries)

  private def testPath(variable: String)(using Frame, AssertScope): Path < Sync =
    System.env[String](variable).map(_.fold(fail(s"$variable isn't set"))(Path(_)))

  private def text(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString
end InspectTest
