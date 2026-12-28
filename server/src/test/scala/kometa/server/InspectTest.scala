package kometa.server

import kometa.TestRepository.*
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
  ScalaSources,
  ScalaVersion,
  Signature,
  SourceEntry,
  SourceLine,
  SourcesJar,
  Version
}
import kometa.scala3.{ Scala213Language, Scala3Language }
import kometa.server.domain.{
  Coordinates,
  DependenciesUnavailable,
  FetchFailed,
  Indexed,
  InspectInput,
  SbtStart,
  WorkspaceName
}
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

  private val inheritedGreeting =
    """kometa.server.fixture.Inspected.greeting from .tasty, module server-test.
      |class Inspected extends Object, Named  // /repos/kometa/server/src/test/scala/kometa/server/fixture/Inspected.scala:8
      |  Inherited from kometa.server.fixture.Named  // /repos/kometa/server/src/test/scala/kometa/server/fixture/Inspected.scala:4
      |    def greeting: String  // line 6""".stripMargin

  "a compiled class shows its and its companion's members, then what it inherits, from .tasty" in:
    for
      definitions <- fixture
      classes <- testPath("KOMETA_SERVER_TEST_CLASSES")
      outcome <- reply(
        Chunk(searched(definitions, Chunk(classpath(classes, Chunk(classes))))),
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

  "a 2.13 class's own members take their lines from sources, overloads by their parameters' names" in:
    val overloads = Path("modules/tasty-scala213/src/main/scala/kometa/scala213/Overloads.scala")
    for
      definitions <- Scala213Language.outline(overloads, overloadsText)
      classes <- testPath("KOMETA_SCALA213_CLASSES")
      outcome <- reply(
        Chunk(searched(definitions, Chunk(classpath(classes, Chunk(classes))))),
        InspectInput("Overloads")
      )
    yield
      val path = s"/repos/kometa/$overloads"
      val expected =
        s"""kometa.scala213.Overloads from Scala 2.13 class file, module server-test.
           |class Overloads extends AnyRef  // $path:4
           |  Constructors:
           |    def this(size: Int)  // line 4
           |    def this(text: String)  // line 5
           |    def this(size: Long)  // line 6
           |  Members:
           |    val size: Int  // line 4
           |    def add(value: Int): Int  // line 7
           |    def add(value: String): Int  // line 9
           |    def sorted[A](values: List[A])(implicit evidence$$1: Ordering[A]): List[A]  // line 10
           |    def sorted(values: Array[Int]): Array[Int]  // line 11
           |    class Inner extends AnyRef  // line 12
           |    object Inner extends AnyRef  // line 13
           |object Overloads extends AnyRef  // $path:18
           |  Members:
           |    def empty: Overloads  // line 19""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))
    end for

  "a 2.13 public constructor doesn't take a hidden private constructor's line" in:
    val overloads = Path("modules/tasty-scala213/src/main/scala/kometa/scala213/Overloads.scala")
    for
      definitions <- Scala213Language.outline(overloads, overloadsText)
      classes <- testPath("KOMETA_SCALA213_CLASSES")
      outcome <- reply(
        Chunk(searched(definitions, Chunk(classpath(classes, Chunk(classes))))),
        InspectInput("Hidden")
      )
    yield
      val expected =
        s"""kometa.scala213.Hidden from Scala 2.13 class file, module server-test.
           |class Hidden extends AnyRef  // /repos/kometa/$overloads:26
           |  Constructors:
           |    def this(value: String)  // line 27""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a 2.13 member shows each overload at its own line, private ones included" in:
    val overloads = Path("modules/tasty-scala213/src/main/scala/kometa/scala213/Overloads.scala")
    for
      definitions <- Scala213Language.outline(overloads, overloadsText)
      classes <- testPath("KOMETA_SCALA213_CLASSES")
      outcome <- reply(
        Chunk(searched(definitions, Chunk(classpath(classes, Chunk(classes))))),
        InspectInput("Overloads.add")
      )
    yield
      val expected =
        s"""kometa.scala213.Overloads.add from Scala 2.13 class file, module server-test.
           |class Overloads extends AnyRef  // /repos/kometa/$overloads:4
           |  Members:
           |    def add(value: Int): Int  // line 7
           |    private def add(value: Long): Int  // line 8
           |    def add(value: String): Int  // line 9""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))
    end for

  "a class is read from a later root when an earlier one holds only its package object" in:
    val overloads = Path("modules/tasty-scala213/src/main/scala/kometa/scala213/Overloads.scala")
    for
      definitions <- Scala213Language.outline(overloads, overloadsText)
      classes <- testPath("KOMETA_SCALA213_CLASSES")
      packageObject <- Path.run(Path.tempDir("kometa-classes"))
      bytes <- Path.run((classes / "kometa/scala213/package.class").readBytes)
      _ <- Path.run((packageObject / "kometa/scala213/package.class").writeBytes(bytes))
      outcome <- reply(
        Chunk(searched(definitions, Chunk(classpath(packageObject, Chunk(packageObject, packageObject, classes))))),
        InspectInput("Overloads.empty")
      )
    yield
      val header = text(outcome).linesIterator.next()
      assert(header == "kometa.scala213.Overloads.empty from Scala 2.13 class file, module server-test.", text(outcome))

  "a 2.13 class in two modules' same-named files shows the inspected module's file, in either index order" in:
    inTwoModules("Overloads.empty").map: answers =>
      val wrong = answers.filter((baseName, shift, answer) => answer != overloadsEmpty(baseName, shift))
      assert(wrong.isEmpty, wrong.map(_._3).mkString("\n\n"))

  "before the build loads, a 2.13 class in two modules' same-named files shows the inspected module's file" in:
    for
      repository <- gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- write(repository, s"a/src/main/scala/$overloadsFile", overloadsText)
      _ <- write(repository, s"b/src/main/scala/$overloadsFile", s"\n$overloadsText")
      (modules, sources) <- twoModules(repository)
      cache <- Path.run(Path.tempDir("kometa-cache"))
      _ <- SavedJars.writeClasspaths(cache, repository, modules)
      _ <- SavedJars.writeSources(cache, repository, sources)
      dependencies <- DependencyIndex.init(cache)
      workspaces <- Workspaces.init(
        Chunk(repository),
        dependencies,
        cache,
        SbtStart.OnFirstCall,
        start = _ => Kyo.unit,
        shutdown = _ => Kyo.unit
      )
      // Git lists `a`'s file first, so `b-test` gets its own only from the saved sources.
      answers <- Kyo.foreach(Chunk(("a", 0), ("b", 1))): (baseName, shift) =>
        Inspect
          .search(workspaces.all, dependencies, InspectInput("Overloads.empty", module = Present(s"$baseName-test")))
          .map(outcome => (baseName, shift, text(outcome)))
    yield
      val wrong = answers.filter((baseName, shift, answer) => answer != overloadsEmpty(baseName, shift, repository))
      assert(wrong.isEmpty, wrong.map(_._3).mkString("\n\n"))

  "a 2.13 ancestor in two modules' same-named files shows the inspected module's file, in either index order" in:
    inTwoModules("Sized").map: answers =>
      val wrong = answers.filterNot: (baseName, shift, answer) =>
        val path = s"/repos/kometa/$baseName/src/main/scala/$overloadsFile"
        answer.linesIterator.contains(s"  Inherited from kometa.scala213.Overloads  // $path:${4 + shift}")
      assert(wrong.isEmpty, wrong.map(_._3).mkString("\n\n"))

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
      outcome <- reply(
        Chunk(searched(definitions, Chunk(dependent, classpath(classes, Chunk(classes))))),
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
    inKyoData("kyo.Maybe.map").map: outcome =>
      val lines = text(outcome).linesIterator.toList
      assert(
        !outcome.isError && lines.head == "kyo.Maybe.map from .tasty, module server-test." &&
          lines(1).startsWith("opaque type Maybe[+A]") && lines(2) == "  Members:" &&
          lines.drop(3).nonEmpty &&
          lines.drop(3).forall(line => line.startsWith("    extension ") && line.contains(" def map[")),
        text(outcome)
      )

  "a nested type is inspected whole, not as its owner's member" in:
    inKyoData("kyo.Chunk.Indexed").map: outcome =>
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
      outcome <- reply(
        Chunk(searched(copies ++ definitions, Chunk(classpath(classes, Chunk(classes))))),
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
      outcome <- reply(
        Chunk(searched(copies ++ definitions, Chunk(classpath(Path("/repos/kometa/missing"), Chunk.empty)))),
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
      outcome <- reply(
        Chunk(searched(definitions, Chunk(classpath(classes, Chunk(classes))))),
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
        s"""kometa.server.fixture.Inspected from sources: no module's classpath holds its .tasty or class file yet. Missing: inherited members and inferred types. Compile the module holding $path, then call inspect again.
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
      filtered <- reply(indexed, InspectInput("Inspected.name", module = Present("server")))
      unfiltered <- reply(indexed, InspectInput("Inspected.name"))
    yield
      val header = text(filtered).linesIterator.next()
      assert(
        !filtered.isError && header.contains("module server's classpath doesn't hold its .tasty or class file.") &&
          header.contains("Retry without the module filter.") && !header.contains("Compile module server") &&
          text(unfiltered).startsWith("kometa.server.fixture.Inspected.name from .tasty, module server-test."),
        s"${text(filtered)}\n${text(unfiltered)}"
      )

  "an uncompiled class's member shows every overload from sources" in:
    uncompiledFixture("Inspected.add").map: outcome =>
      val path = s"/repos/kometa/$source"
      val expected =
        s"""kometa.server.fixture.Inspected.add from sources: no module's classpath holds its .tasty or class file yet. Missing: inherited members and inferred types. Compile the module holding $path, then call inspect again.
           |class Inspected(val size: Int) extends Named  // $path:8
           |  Members:
           |    def add(value: Int): Int  // line 12
           |    def add(value: String): Int  // line 13""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "an uncompiled class's constructor field is a member from sources" in:
    uncompiledFixture("Inspected.size").map: outcome =>
      val path = s"/repos/kometa/$source"
      val expected =
        s"""kometa.server.fixture.Inspected.size from sources: no module's classpath holds its .tasty or class file yet. Missing: inherited members and inferred types. Compile the module holding $path, then call inspect again.
           |class Inspected(val size: Int) extends Named  // $path:8
           |  Members:
           |    val size: Int  // line 8""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "an uncompiled class's private member shows from sources when asked for" in:
    uncompiledFixture("Inspected.hidden").map: outcome =>
      val path = s"/repos/kometa/$source"
      val expected =
        s"""kometa.server.fixture.Inspected.hidden from sources: no module's classpath holds its .tasty or class file yet. Missing: inherited members and inferred types. Compile the module holding $path, then call inspect again.
           |class Inspected(val size: Int) extends Named  // $path:8
           |  Members:
           |    private val hidden  // line 15""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "a member an uncompiled class doesn't declare is an error naming close ones and how to get the rest" in:
    uncompiledFixture("Inspected.ad").map: outcome =>
      val path = s"/repos/kometa/$source"
      val expected =
        s"""kometa.server.fixture.Inspected declares no member named "ad". Close names: add.
           |Searched sources only: no module's classpath holds its .tasty or class file yet. Missing: inherited members and inferred types. Compile the module holding $path, then call inspect again.""".stripMargin
      assert(outcome.isError && text(outcome) == expected, text(outcome))

  "before the build's classpaths load, the answer comes from sources" in:
    fixture.map: definitions =>
      reply(Chunk(searched(definitions, classpaths = Chunk.empty)), InspectInput("Inspected"))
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
      reply(
        Chunk(searched(definitions :+ other, classpaths = Chunk.empty)),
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
      outcome <- reply(
        Chunk(searched(definitions, Chunk(classpath(classes, Chunk(classes))))),
        InspectInput("Inspected", module = Present("nope"))
      )
    yield assert(outcome.isError && text(outcome) == "Unknown module: nope. Known: server-test.", text(outcome))

  "a dependency's class is read from its jar and located in its sources jar" in:
    for
      (kyoData, sources) <- kyoDataSources()
      pending <- Kyo.foreach(Chunk("a", "b"))(otherJar)
      cache <- Path.run(Path.tempDir("kometa-cache"))
      parsing <- Meter.initSemaphore(1)
      dependencies <- DependencyIndex.init(cache, parsing)
      _ <- dependencies.await(sources, Set.empty)
      // Holding `parsing`'s only permit keeps the other jars indexing.
      outcome <- parsing.run(
        Inspect.reply(
          Chunk(searched(Chunk.empty, Chunk(classpath(Path("/repos/kometa/classes"), Chunk(kyoData))))),
          dependencies,
          sources +: pending,
          InspectInput("kyo.Chunk")
        )
      )
      _ <- Kyo.foreach(pending)(dependencies.await(_, Set.empty))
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
      (kyoData, sources) <- kyoDataSources()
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
      (kyoData, sources) <- kyoDataSources()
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

  "an artifact whose jar holds only Scala 2.12 class files is answered from its sources jar" in:
    for
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      sources = SourcesJar(folder / "thing_2.12-1.0-sources.jar", Artifact("thing_2.12"), Present(Version("1.0")))
      binary = folder / "thing_2.12-1.0.jar"
      _ <- TestJar.write(sources.path, "thing/Thing.scala" -> thingText)
      _ <- TestJar.write(binary, "thing/Thing.class" -> scala212Class)
      outcome <- inArtifact(Result.succeed(Present(sources)), _ => Result.succeed(Chunk(binary)), InspectInput("Thing"))
    yield
      val expected =
        """thing.Thing from sources: its jar holds no .tasty or Scala 2.13 class file; Java and Scala 2.12 and older aren't supported. Missing: inherited members and inferred types. There's no fuller answer.
          |class Thing  // thing_2.12:1.0 thing/Thing.scala:3
          |  Members:
          |    def name: String  // line 4""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "with an unusable DB, a workspace type shows, then that dependencies are unavailable" in:
    for
      cache <- UnusableCache.init
      dependencies <- DependencyIndex.init(cache)
      workspace <- UnusableCache.workspace(
        cache,
        dependencies,
        "src/Shapes.scala" -> "package shapes\n\nclass Circle\n"
      )
      outcome <- Inspect.search(Chunk(workspace), dependencies, InspectInput("shapes.Circle"))
      message <- UnusableCache.message(dependencies)
    yield
      val file = workspace.path / "src/Shapes.scala"
      val expected =
        s"""shapes.Circle from sources: the build's classpaths aren't loaded yet. Missing: inherited members and inferred types. Compile the module holding $file, then call inspect again.
           |class Circle  // $file:3
           |$message""".stripMargin
      assert(!outcome.isError && text(outcome) == expected, text(outcome))

  "with an unusable DB, an artifact's type is an error saying dependencies are unavailable" in:
    for
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      sources = SourcesJar(folder / "thing_2.12-1.0-sources.jar", Artifact("thing_2.12"), Present(Version("1.0")))
      _ <- TestJar.write(sources.path, "thing/Thing.scala" -> thingText)
      cache <- UnusableCache.init
      dependencies <- DependencyIndex.init(cache)
      fetcher = FakeFetcher(Result.succeed(Present(sources)), _ => Result.succeed(Chunk.empty))
      outcome <- Inspect.inArtifact(
        "org.example::thing:1.0",
        fetcher,
        FakeFinder(),
        dependencies,
        InspectInput("Thing")
      )
      message <- UnusableCache.message(dependencies)
    yield assert(outcome.isError && text(outcome) == message, text(outcome))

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

  "an artifact at latest.stable reads .tasty from jars at its sources jar's version" in:
    for
      (kyoData, sources) <- kyoDataSources()
      jars = (coordinates: Coordinates) =>
        if coordinates.value == "org.example::thing:1.0" then Result.succeed(Chunk(kyoData))
        else Result.fail(FetchFailed(s"Fetched ${coordinates.value}"))
      outcome <- inArtifact(
        Result.succeed(Present(sources)),
        jars,
        InspectInput("kyo.Chunk"),
        "org.example::thing:latest.stable"
      )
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
      (_, sources) <- kyoDataSources()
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

  "inspecting a dependency's type reads only its files' definitions" in:
    for
      (kyoData, sources) <- kyoDataSources(withOther)
      unrelated <- otherJar("unrelated")
      cache <- Path.run(Path.tempDir("kometa-cache"))
      dependencies <- DependencyIndex.init(cache)
      _ <- Kyo.foreach(Chunk(sources, unrelated))(dependencies.await(_, Set.empty))
      recording <- RecordingIndex.init(dependencies)
      outcome <- Inspect.reply(
        Chunk(searched(Chunk.empty, Chunk(classpath(Path("/repos/kometa/classes"), Chunk(kyoData))))),
        recording,
        Chunk(sources, unrelated),
        InspectInput("kyo.Chunk")
      )
      requested <- recording.requested.get
    yield
      assert(!outcome.isError && text(outcome).startsWith("kyo.Chunk from .tasty"), text(outcome))
      assert(requested == Chunk((sources, Set(JarEntry("kyo/Chunk.scala")))), requested.toString)

  "workspace inspect uses the original jar stamp without waiting for a replacement" in:
    val file = "thing/Thing.scala"
    val original = "package thing\n\nclass Thing:\n  def original: Int = 1\n"
    val replacement = "package thing\n\n\nclass Thing:\n  def replacementMember: String = \"new\"\n"
    val input = InspectInput("thing.Thing")
    for
      folder <- Path.run(Path.tempDir("kometa-inspect"))
      sources = SourcesJar(folder / "thing-sources.jar", Artifact("thing"), version = Absent)
      _ <- TestJar.write(sources.path, file -> original)
      parsing <- Meter.initSemaphore(1)
      dependencies <- DependencyIndex.init(folder, parsing)
      _ <- dependencies.await(sources, entries = Set.empty)
      replace = Abort.recover[FileSystemException](error => fail(error.getMessage))(
        TestJar.write(sources.path, file -> replacement)
      )
      recording <- RecordingIndex.init(dependencies, beforePinnedRead = replace)
      originalOutcome <- parsing.run(Inspect.reply(Chunk.empty, recording, Chunk(sources), input))
      _ <- TestJar.write(sources.path, file -> original)
      _ <- dependencies.await(sources, entries = Set.empty)
      recordingReplacement <- RecordingIndex.init(
        dependencies,
        beforePinnedRead = replace.andThen(dependencies.await(sources, entries = Set.empty)).unit
      )
      skipped <- Inspect.reply(Chunk.empty, recordingReplacement, Chunk(sources), input)
    yield
      val originalText = text(originalOutcome)
      assert(!originalOutcome.isError && originalText.contains("def original: Int"), originalText)
      val skippedText = text(skipped)
      assert(skipped.isError && skippedText.contains(s"Skipped ${sources.path}: its index changed"), skippedText)
    end for

  "inspecting an artifact's type reads only its files' definitions" in:
    for
      (kyoData, sources) <- kyoDataSources(withOther)
      cache <- Path.run(Path.tempDir("kometa-cache"))
      dependencies <- DependencyIndex.init(cache)
      recording <- RecordingIndex.init(dependencies)
      fetcher = FakeFetcher(Result.succeed(Present(sources)), _ => Result.succeed(Chunk(kyoData)))
      outcome <- Inspect.inArtifact(
        "org.example::thing:1.0",
        fetcher,
        FakeFinder(),
        recording,
        InspectInput("kyo.Chunk")
      )
      requested <- recording.requested.get
    yield
      assert(!outcome.isError && text(outcome).startsWith("kyo.Chunk from .tasty"), text(outcome))
      assert(requested == Chunk((sources, Set(JarEntry("kyo/Chunk.scala")))), requested.toString)

  /** `Overloads.scala` in the 2.13 test classes' sources. */
  private val overloadsText =
    """package kometa.scala213
      |
      |/** Overloads sharing parameter names, a private one between them, a context bound, and a nested companion pair. */
      |class Overloads(val size: Int) {
      |  def this(text: String) = this(text.length)
      |  def this(size: Long) = this(size.toInt)
      |  def add(value: Int): Int = size + value
      |  private def add(value: Long): Int = add(value.toInt)
      |  def add(value: String): Int = add(value.length.toLong)
      |  def sorted[A: Ordering](values: List[A]): List[A] = values.sorted
      |  def sorted(values: Array[Int]): Array[Int] = values.sorted
      |  class Inner(val value: Int)
      |  object Inner {
      |    def zero: Inner = new Inner(0)
      |  }
      |}
      |
      |object Overloads {
      |  def empty: Overloads = new Overloads(0)
      |}
      |
      |/** Inherits from a class in the same sources. */
      |class Sized extends Overloads(1)
      |
      |/** A private constructor sharing its parameter's name with a public one. */
      |class Hidden private (value: Int) {
      |  def this(value: String) = this(value.length)
      |}
      |""".stripMargin

  private val overloadsFile = "kometa/scala213/Overloads.scala"

  /** `Overloads.empty` inspected in `<baseName>-test`, whose file under `root` is `shift` lines down. */
  private def overloadsEmpty(baseName: String, shift: Int, root: Path = Path("/repos/kometa")): String =
    val line = 18 + shift
    s"""kometa.scala213.Overloads.empty from Scala 2.13 class file, module $baseName-test.
       |object Overloads extends AnyRef  // ${root / baseName / "src/main/scala" / overloadsFile}:$line
       |  Members:
       |    def empty: Overloads  // line ${line + 1}""".stripMargin

  /** Modules `a-test` and `b-test`, each compiling its own `Overloads.scala` from its source folder under `root`. */
  private def twoModules(root: Path)(using
      Frame,
      AssertScope
  ): (Chunk[ModuleClasspath], Chunk[ScalaSources]) < (Sync & Scope & Abort[FileSystemException]) =
    for
      classes <- testPath("KOMETA_SCALA213_CLASSES")
      copied <- Path.run(Path.tempDir("kometa-classes"))
      _ <- Kyo.foreachDiscard(Chunk("Overloads.class", "Overloads$.class", "Sized.class")): name =>
        Path.run((classes / "kometa/scala213" / name).readBytes.map((copied / "kometa/scala213" / name).writeBytes(_)))
    yield
      val modules = Chunk(classpath(classes, Chunk(classes), "a"), classpath(copied, Chunk(copied), "b"))
      val sources = Chunk("a", "b").map: baseName =>
        val folder = SourceEntry(root / baseName / "src/main/scala", isDirectory = true, generated = false)
        ScalaSources(ModuleId(s"$baseName-test"), ScalaVersion("2.13.18"), Chunk(folder))
      (modules, sources)

  /** `query` inspected in modules `a-test` and `b-test`, each compiling its own `Overloads.scala`, `b`'s shifted a line
    * down, with either's definitions first in the index: each answer with its module's base name and shift.
    */
  private def inTwoModules(query: String)(using
      Frame,
      AssertScope
  ): Chunk[(String, Int, String)] < (Async & Scope & Abort[FileSystemException | ParseError]) =
    for
      inA <- Scala213Language.outline(Path(s"a/src/main/scala/$overloadsFile"), overloadsText)
      inB <- Scala213Language.outline(Path(s"b/src/main/scala/$overloadsFile"), s"\n$overloadsText")
      (modules, sources) <- twoModules(Path("/repos/kometa"))
      answers <- Kyo.foreach(Chunk(("a", 0), ("b", 1))): (baseName, shift) =>
        Kyo.foreach(Chunk(inA ++ inB, inB ++ inA)): definitions =>
          reply(
            Chunk(searched(definitions, modules, sources)),
            InspectInput(query, module = Present(s"$baseName-test"))
          )
            .map(outcome => (baseName, shift, text(outcome)))
    yield answers.flatten

  private val thingText =
    """package thing
      |
      |class Thing {
      |  def name: String = "thing"
      |}
      |""".stripMargin

  /** A class file holding a Scala 2.12 signature: version 5.0, without entries. */
  private val scala212Class: Array[Byte] =
    def u2(value: Int): Seq[Int] = Seq(value >> 8, value & 0xff)
    // The last is the signature's bytes 5, 0, 0 as Scala 2 stores them: 7 bits a byte, each plus 1.
    val texts = Seq("ScalaSig", "RuntimeVisibleAnnotations", "Lscala/reflect/ScalaSignature;", "bytes")
      .map(_.map(_.toInt)) :+ Seq(6, 1, 1, 1)
    val constants = texts.flatMap(text => 1 +: (u2(text.size) ++ text))
    // `ScalaSignature(bytes = <the last constant>)`
    val annotations = u2(1) ++ u2(3) ++ u2(1) ++ u2(4) ++ Seq('s'.toInt) ++ u2(texts.size)
    // Access flags, this class and superclass, then no interfaces, fields or methods.
    val members = Seq(0, 0x21, 0, 1, 0, 0) ++ Seq.fill(6)(0)
    val attributes = u2(2) ++ u2(1) ++ Seq.fill(4)(0) ++ u2(2) ++ Seq(0, 0) ++ u2(annotations.size) ++ annotations
    (Seq(0xca, 0xfe, 0xba, 0xbe, 0, 0, 0, 52) ++ u2(texts.size + 1) ++ constants ++ members ++ attributes)
      .map(_.toByte)
      .toArray

  private val chunkText =
    """package kyo
      |
      |sealed abstract class Chunk[+A]
      |
      |object Chunk:
      |  sealed abstract class Indexed[A] extends Chunk[A]
      |""".stripMargin

  /** kyo-data's `Chunk.scala`, and an unrelated file beside it. */
  private val withOther = Chunk("kyo/Chunk.scala" -> chunkText, "kyo/Other.scala" -> "package kyo\n\nclass Other\n")

  /** A copy of kyo-data's jar, and a sources jar beside it holding `entries`. */
  private def kyoDataSources(entries: Chunk[(String, String)] = Chunk("kyo/Chunk.scala" -> chunkText))(using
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
      _ <- TestJar.write(sources.path, entries*)
    yield (folder / name, sources)

  /** A sources jar of artifact `<name>_3` declaring `<name>.Other`. */
  private def otherJar(name: String)(using Frame): SourcesJar < (Sync & Scope & Abort[FileSystemException]) =
    for
      folder <- Path.run(Path.tempDir("kometa-artifact"))
      jar = SourcesJar(folder / s"${name}_3-1.0-sources.jar", Artifact(s"${name}_3"), Present(Version("1.0")))
      _ <- TestJar.write(jar.path, s"$name/Other.scala" -> s"package $name\n\nclass Other\n")
    yield jar

  /** inspect's answer in `searched`, with no dependencies. */
  private def reply(searched: Chunk[Inspect.Searched], input: InspectInput)(using
      Frame
  ): ToolOutcome < (Async & Scope & Abort[FileSystemException]) =
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      dependencies <- DependencyIndex.init(cache)
      outcome <- Inspect.reply(searched, dependencies, jars = Chunk.empty, input)
    yield outcome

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
      outcome <- Inspect.inArtifact(artifact, FakeFetcher(sources, jars), FakeFinder(), dependencies, input)
    yield outcome

  private def fixture(using Frame): Chunk[Definition] < Abort[ParseError] = Scala3Language.outline(source, fixtureText)

  /** Inspects `name` in the fixture, with no module's classpath holding its `.tasty` files. */
  private def uncompiledFixture(name: String)(using
      Frame
  ): ToolOutcome < (Async & Scope & Abort[FileSystemException | ParseError]) =
    fixture.map: definitions =>
      reply(
        Chunk(searched(definitions, Chunk(classpath(Path("/repos/kometa/missing"), Chunk.empty)))),
        InspectInput(name)
      )

  /** Inspects `name` in the compiled fixture. */
  private def compiledFixture(name: String, limit: Int = 30)(using
      Frame,
      AssertScope
  ): ToolOutcome < (Async & Scope & Abort[FileSystemException | ParseError]) =
    for
      definitions <- fixture
      classes <- testPath("KOMETA_SERVER_TEST_CLASSES")
      outcome <- reply(
        Chunk(searched(definitions, Chunk(classpath(classes, Chunk(classes))))),
        InspectInput(name, limit = limit)
      )
    yield outcome

  /** Inspects `name` in kyo-data's jar, beside a sources jar declaring `kyo.Maybe` and `kyo.Chunk`. */
  private def inKyoData(name: String)(using
      Frame,
      AssertScope
  ): ToolOutcome < (Async & Scope & Abort[FileSystemException | DependenciesUnavailable]) =
    val maybeText = "package kyo\n\nopaque type Maybe[+A] = A\n\nobject Maybe\n"
    for
      (kyoData, sources) <- kyoDataSources(Chunk("kyo/Maybe.scala" -> maybeText, "kyo/Chunk.scala" -> chunkText))
      cache <- Path.run(Path.tempDir("kometa-cache"))
      dependencies <- DependencyIndex.init(cache)
      _ <- dependencies.await(sources, Set.empty)
      outcome <- Inspect.reply(
        Chunk(searched(Chunk.empty, Chunk(classpath(Path("/repos/kometa/classes"), Chunk(kyoData))))),
        dependencies,
        Chunk(sources),
        InspectInput(name)
      )
    yield outcome
  end inKyoData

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

  private def searched(
      definitions: Chunk[Definition],
      classpaths: Chunk[ModuleClasspath],
      sources: Chunk[ScalaSources] = Chunk.empty
  ): Inspect.Searched =
    val snapshot = IndexSnapshot(definitions, failedFiles = Chunk.empty)
    Inspect.Searched(Indexed(WorkspaceName("kometa"), Path("/repos/kometa"), Right(snapshot)), classpaths, sources)

  /** Test module `<baseName>-test`'s classpath. */
  private def classpath(classFolder: Path, entries: Chunk[Path], baseName: String = "server"): ModuleClasspath =
    val module =
      Module(
        ModuleId(s"$baseName-test"),
        ModuleName(s"$baseName-test"),
        baseName,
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
