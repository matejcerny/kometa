package kometa.server

import kometa.domain.{
  Artifact,
  Definition,
  DefinitionName,
  IndexSnapshot,
  JarEntry,
  Kind,
  Location,
  Module,
  ModuleClasspath,
  ModuleId,
  ModuleName,
  ParseError,
  Platform,
  Signature,
  SourceLine,
  Version
}
import kometa.scala3.Scala3Language
import kometa.server.domain.{ DependencyMatches, Indexed, InspectInput, WorkspaceName }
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
      |""".stripMargin

  private val noDependencies = DependencyMatches(Chunk.empty, pending = 0)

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
        lines.head.endsWith("Compile module server-test, then call inspect again.") &&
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
    fixture.map: definitions =>
      Inspect
        .reply(
          Chunk(searched(definitions, Chunk(classpath(Path("/repos/kometa/missing"), Chunk.empty)))),
          noDependencies,
          InspectInput("Inspected")
        )
        .map: outcome =>
          val path = s"/repos/kometa/$source"
          val expected =
            s"""kometa.server.fixture.Inspected from sources: no module's classpath holds its .tasty file yet. Missing: inherited members and inferred types. Compile the module holding $path, then call inspect again.
               |class Inspected(val size: Int) extends Named  // $path:8
               |  Constructors:
               |    def this(text: String)  // line 9
               |  Members:
               |    def name: String  // line 10
               |    def twice  // line 11
               |    def add(value: Int): Int  // line 12
               |    def add(value: String): Int  // line 13
               |    def plus(value: Int): Int  // line 14
               |object Inspected  // $path:17
               |  Members:
               |    def empty: Inspected  // line 18""".stripMargin
          assert(!outcome.isError && text(outcome) == expected, text(outcome))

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
        val binary = kyoData.name.getOrElse("kyo-data.jar").stripSuffix(".jar")
        val sourcesJar = Path(s"/cache/$binary-sources.jar")
        val chunk = Definition(
          DefinitionName("kyo.Chunk"),
          Kind.Class,
          Location.Dependency(sourcesJar, Artifact("kyo-data_3"), Present(Version("1.0")), JarEntry("kyo/Chunk.scala")),
          SourceLine(1),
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

  private def fixture(using Frame): Chunk[Definition] < Abort[ParseError] = Scala3Language.outline(source, fixtureText)

  private def definition(name: String, kind: Kind, line: Int): Definition =
    Definition(DefinitionName(name), kind, Location.Workspace(source), SourceLine(line), Signature(s"trait $name"))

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
