package kometa.scala3

import kometa.*
import kometa.domain.*
import kyo.*
import kyo.test.*

class Scala3LanguageTest extends Test[Any]:
  private val path = Path("src/A.scala")

  "every kind of definition is outlined with its signature" in:
    val text =
      """package kometa
        |
        |final case class Version(major: Int) derives CanEqual
        |sealed trait Shape[A] extends Product:
        |  def area(scale: Double): Double
        |  val sides: Int
        |  var label: String
        |  type Unit <: String
        |  given order: Ordering[A]
        |object Shape:
        |  def unit[A]: Shape[A] = ???
        |  val Default, Fallback: Int = 1
        |  val (width, height) = (1, 2)
        |  var count = 0
        |  type Id = String
        |  opaque type Code = Int
        |  given ordering: Ordering[Int] = Ordering.Int
        |  given showing: Show[Int] with
        |    def show(value: Int): String = value.toString
        |enum Color:
        |  case Red, Green
        |  case Rgb(red: Int) extends Color
        |package object util:
        |  def helper: Int = 1
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val expected = Chunk(
          ("kometa.Version", Kind.Class, "final case class Version(major: Int) derives CanEqual"),
          ("kometa.Version.major", Kind.Val, "val major: Int"),
          ("kometa.Shape", Kind.Trait, "sealed trait Shape[A] extends Product"),
          ("kometa.Shape.area", Kind.Method, "def area(scale: Double): Double"),
          ("kometa.Shape.sides", Kind.Val, "val sides: Int"),
          ("kometa.Shape.label", Kind.Var, "var label: String"),
          ("kometa.Shape.Unit", Kind.Type, "type Unit <: String"),
          ("kometa.Shape.order", Kind.Given, "given order: Ordering[A]"),
          ("kometa.Shape", Kind.Object, "object Shape"),
          ("kometa.Shape.unit", Kind.Method, "def unit[A]: Shape[A]"),
          ("kometa.Shape.Default", Kind.Val, "val Default: Int"),
          ("kometa.Shape.Fallback", Kind.Val, "val Fallback: Int"),
          ("kometa.Shape.width", Kind.Val, "val (width, height)"),
          ("kometa.Shape.height", Kind.Val, "val (width, height)"),
          ("kometa.Shape.count", Kind.Var, "var count"),
          ("kometa.Shape.Id", Kind.Type, "type Id = String"),
          ("kometa.Shape.Code", Kind.Type, "opaque type Code = Int"),
          ("kometa.Shape.ordering", Kind.Given, "given ordering: Ordering[Int]"),
          ("kometa.Shape.showing", Kind.Given, "given showing: Show[Int]"),
          ("kometa.Shape.showing.show", Kind.Method, "def show(value: Int): String"),
          ("kometa.Color", Kind.Enum, "enum Color"),
          ("kometa.Color.Red", Kind.EnumCase, "case Red"),
          ("kometa.Color.Green", Kind.EnumCase, "case Green"),
          ("kometa.Color.Rgb", Kind.EnumCase, "case Rgb(red: Int) extends Color"),
          ("kometa.util", Kind.Object, "package object util"),
          ("kometa.util.helper", Kind.Method, "def helper: Int")
        )
        val actual = definitions.map(definition => (definition.name, definition.kind, definition.signature))
        assert(actual == expected, actual.mkString("\n"))

  "a signature drops annotations, comments and line breaks; the line is the name's" in:
    val text =
      """/** Docs. */
        |@deprecated("old", "1.0") // why
        |private[kometa] def parse[A](
        |    text: String, // the input
        |    strict: Boolean
        |)(using Ordering[A]): Either[String, A] =
        |  ???
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val signature =
          "private[kometa] def parse[A](text: String, strict: Boolean)(using Ordering[A]): Either[String, A]"
        val expected =
          Chunk(
            Definition(
              DefinitionName("parse"),
              Kind.Method,
              Location.Workspace(path),
              line = SourceLine(3),
              LineRange(SourceLine(2), SourceLine(7)),
              Signature(signature)
            )
          )
        assert(definitions == expected, definitions.toString)

  "a definition's lines run from its annotations to its `end` marker, without its Scaladoc" in:
    val text =
      """/** Docs. */
        |@deprecated("old", "1.0")
        |final class Sized:
        |  def size: Int =
        |    1
        |  end size
        |  def plain: Int = 1
        |end Sized
        |object Sized
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val actual = definitions.map(definition => (definition.name.value, definition.line, lines(definition)))
        val expected = Chunk(
          ("Sized", SourceLine(3), (2, 8)),
          ("Sized.size", SourceLine(4), (4, 6)),
          ("Sized.plain", SourceLine(7), (7, 7)),
          ("Sized", SourceLine(9), (9, 9))
        )
        assert(actual == expected, actual.mkString("\n"))

  "every name a statement declares gets the whole statement's lines" in:
    val text =
      """object Shape:
        |  val (width, height) =
        |    (1, 2)
        |  val Default, Fallback: Int = 1
        |enum Color:
        |  @deprecated("old", "1.0")
        |  case Red,
        |    Green
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val actual = definitions.map(definition => (definition.name.value, definition.line, lines(definition)))
        val expected = Chunk(
          ("Shape", SourceLine(1), (1, 4)),
          ("Shape.width", SourceLine(2), (2, 3)),
          ("Shape.height", SourceLine(2), (2, 3)),
          ("Shape.Default", SourceLine(4), (4, 4)),
          ("Shape.Fallback", SourceLine(4), (4, 4)),
          ("Color", SourceLine(5), (5, 8)),
          ("Color.Red", SourceLine(7), (6, 8)),
          ("Color.Green", SourceLine(8), (6, 8))
        )
        assert(actual == expected, actual.mkString("\n"))

  "secondary constructors are methods named `this`, on the line of `this`" in:
    val text =
      """class Sized(size: Int):
        |  /** Docs. */
        |  @deprecated("old", "1.0")
        |  private[kometa] def this(
        |      text: String,
        |      strict: Boolean
        |  )(using Ordering[String]) =
        |    this(text.length)
        |  def this() = this(0)
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val actual =
          definitions.map(definition => (definition.name, definition.kind, definition.line, definition.signature))
        val expected = Chunk(
          (DefinitionName("Sized"), Kind.Class, SourceLine(1), Signature("class Sized(size: Int)")),
          (
            DefinitionName("Sized.this"),
            Kind.Method,
            SourceLine(4),
            Signature("private[kometa] def this(text: String, strict: Boolean)(using Ordering[String])")
          ),
          (DefinitionName("Sized.this"), Kind.Method, SourceLine(9), Signature("def this()"))
        )
        assert(actual == expected, actual.mkString("\n"))

  "constructor fields are members on their own line, without defaults or annotations" in:
    val text =
      """case class Entry(key: String, @deprecated("old", "1.0") var count: Int = 0)(extra: Int)
        |class Sized(
        |    plain: Int,
        |    private val hidden: Int,
        |    val size: Int
        |)(using val order: Ordering[Int])
        |trait Named(val name: String)
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val actual = definitions
          .filter(definition => definition.kind == Kind.Val || definition.kind == Kind.Var)
          .map(definition => (definition.name, definition.kind, definition.line, definition.signature))
        val expected = Chunk(
          (DefinitionName("Entry.key"), Kind.Val, SourceLine(1), Signature("val key: String")),
          (DefinitionName("Entry.count"), Kind.Var, SourceLine(1), Signature("var count: Int")),
          (DefinitionName("Sized.hidden"), Kind.Val, SourceLine(4), Signature("private val hidden: Int")),
          (DefinitionName("Sized.size"), Kind.Val, SourceLine(5), Signature("val size: Int")),
          (DefinitionName("Sized.order"), Kind.Val, SourceLine(6), Signature("val order: Ordering[Int]")),
          (DefinitionName("Named.name"), Kind.Val, SourceLine(7), Signature("val name: String"))
        )
        assert(actual == expected, actual.mkString("\n"))

  "a constructor field's lines are its parameter's" in:
    val text =
      """final case class Entry(
        |    key: String,
        |    @deprecated("old", "1.0")
        |    var count: Int =
        |      0
        |)
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val actual = definitions.map(definition => (definition.name.value, definition.line, lines(definition)))
        val expected = Chunk(
          ("Entry", SourceLine(1), (1, 6)),
          ("Entry.key", SourceLine(2), (2, 2)),
          ("Entry.count", SourceLine(4), (3, 5))
        )
        assert(actual == expected, actual.mkString("\n"))

  "a match type is joined onto one line" in:
    val text =
      """type Elem[X] = X match
        |  case String => Char
        |  case Int    => Long
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val signatures = definitions.map(_.signature)
        assert(
          signatures == Chunk("type Elem[X] = X match { case String => Char case Int => Long }"),
          signatures.toString
        )

  "parent constructor arguments are dropped from signatures" in:
    val text =
      """object Spec
        |    extends Suite
        |    with Shared[Repository](
        |      table,
        |      ops =>
        |        given Logger = noop
        |        Resource.pure(ops)
        |    )
        |final case class SweepFailed(count: Int) extends RuntimeException(s"${count} failed")
        |enum Failure(val message: String):
        |  case Missing(id: Int) extends Failure(s"No $id")
        |given base: Base(limit = 1) with
        |  def size: Int = 1
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val signatures = definitions.map(_.signature)
        val expected = Chunk(
          "object Spec extends Suite with Shared[Repository]",
          "final case class SweepFailed(count: Int) extends RuntimeException",
          "val count: Int",
          "enum Failure(val message: String)",
          "val message: String",
          "case Missing(id: Int) extends Failure",
          "given base: Base",
          "def size: Int"
        )
        assert(signatures == expected, signatures.mkString("\n"))

  "nested packages qualify the names inside them" in:
    val text =
      """package kometa
        |package syntax:
        |  val inside = 1
        |package other.deep:
        |  val deeper = 1
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val names = definitions.map(_.name)
        assert(names == Chunk("kometa.syntax.inside", "kometa.other.deep.deeper"), names.toString)

  "top-level definitions are named by their import path" in:
    val text =
      """package kometa
        |
        |import scala.util.Try
        |val DefaultLimit = 50
        |type Id = String
        |given Ordering[Version] = Ordering.by(_.major)
        |extension (text: String) def slug: String = text
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val names = definitions.map(_.name)
        val expected = Chunk("kometa.DefaultLimit", "kometa.Id", "kometa.given_Ordering_Version", "kometa.slug")
        assert(names == expected, names.toString)

  "anonymous givens get the compiler's names" in:
    // Names checked against scalac 3.9.0.
    val cases = Chunk(
      "given Ordering[Version] = ???" -> "given_Ordering_Version",
      "given [T](using Ord[T]): Ord[List[T]] = ???" -> "given_Ord_List",
      "given [T: Ord] => Ord[Vector[T]] = ???" -> "given_Ord_Vector",
      "given Ord[Int] => Ord[Option[Int]] = ???" -> "given_Ord_Option",
      "given [T] => (ord: Ord[T]) => Ord[Set[T]] = ???" -> "given_Ord_Set",
      "given Ord[Int] => Ord[Long] => Ord[(Int, Long)] = ???" -> "given_Ord_Int_Long",
      "given Codec[(Int, String)] = ???" -> "given_Codec_Int_String",
      "given Codec[(Int, List[String])] = ???" -> "given_Codec_Int_List",
      "given (Int, String) = ???" -> "given_Int_String",
      "given Conversion[String, Int] = ???" -> "given_Conversion_String_Int",
      "given Map[String, List[Int]] = ???" -> "given_Map_String_List",
      "given Ordering[Int => String] = ???" -> "given_Ordering_Function",
      "given Ordering[Int ?=> String] = ???" -> "given_Ordering_Function",
      "given Codec[List[Int] => String] = ???" -> "given_Codec_Function",
      "given Codec[() => Int] = ???" -> "given_Codec_Int",
      "given (String => Int) = ???" -> "given_String_to_Int",
      "given (Int ?=> String) = ???" -> "given_Int_to_String",
      "given ((Int, String) => Boolean) = ???" -> "given_Int_String_to_Boolean",
      "given (Int => List[String]) = ???" -> "given_Int_to_List_String",
      "given ((value: Int) => String) = ???" -> "given_Int_to_String",
      "given Codec[Int Either String] = ???" -> "given_Codec_Either",
      "given (Int Either String) = ???" -> "given_Either_Int_String",
      "given Ordering[Int | String] = ???" -> "given_Ordering_|",
      "given Codec[Int & String] = ???" -> "given_Codec_&",
      "given Functor[[X] =>> Either[String, X]] = ???" -> "given_Functor_Either",
      "given Show[List[?]] = ???" -> "given_Show_List",
      "given Show[?] = ???" -> "given_Show_",
      "given Show[? <: Int] = ???" -> "given_Show_Int",
      "given Show[_ >: Int] = ???" -> "given_Show_Int",
      "given Show[? >: Int <: AnyVal] = ???" -> "given_Show_Int",
      "given Show[? <: Long]" -> "given_Show_Long",
      "given ([@specialized A] => A => A) = ???" -> "given_A",
      "given scala.math.Numeric[Int] = ???" -> "given_Numeric_Int",
      "given Show[java.time.Instant] = ???" -> "given_Show_Instant",
      "given Codec[Outer#Inner] = ???" -> "given_Codec_Inner",
      "given default.type = ???" -> "given_default_type",
      "given Codec[Color.Red.type] = ???" -> "given_Codec_Red_type",
      "given Ordering[Int]" -> "given_Ordering_Int",
      "given Show[Int]:\n    def show(value: Int): String = ???" -> "given_Show_Int",
      "given Show[Long] with\n    def show(value: Long): String = ???" -> "given_Show_Long"
    )
    val text = cases.map((source, _) => s"  $source\n").mkString("object Instances:\n", "", "")
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val actual = definitions.filter(_.kind == Kind.Given).map(_.name.value.stripPrefix("Instances."))
        val wrong = cases
          .zipAll(actual, ("", ""), "")
          .collect:
            case ((source, expected), name) if name != expected => s"$source: expected $expected, got $name"
        assert(wrong.isEmpty, wrong.mkString("\n"))

  "an anonymous given's members are qualified by its name" in:
    val text = "object Instances:\n  given Show[Int]:\n    def show(value: Int): String = ???\n"
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val names = definitions.map(_.name.value)
        assert(names.lastOption.contains("Instances.given_Show_Int.show"), names.toString)

  "an anonymous given keeps its type as the signature and its line" in:
    val text = "object Instances:\n  @nowarn given Ordering[Version] = ???\n  @nowarn given Ordering[Int]\n"
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val expected = Chunk(
          Definition(
            DefinitionName("Instances.given_Ordering_Version"),
            Kind.Given,
            Location.Workspace(path),
            line = SourceLine(2),
            LineRange(SourceLine(2), SourceLine(2)),
            Signature("given Ordering[Version]")
          ),
          Definition(
            DefinitionName("Instances.given_Ordering_Int"),
            Kind.Given,
            Location.Workspace(path),
            line = SourceLine(3),
            LineRange(SourceLine(3), SourceLine(3)),
            Signature("given Ordering[Int]")
          )
        )
        assert(definitions.drop(1) == expected, definitions.toString)

  "an anonymous given's wildcards keep their bounds in the signature" in:
    val text = "object Instances:\n  given Show[? <: Int] = ???\n  given Show[?]\n"
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val signatures = definitions.drop(1).map(_.signature)
        assert(signatures == Chunk("given Show[? <: Int]", "given Show[?]"), signatures.toString)

  "wildcards print as written in signatures" in:
    val text =
      """object Instances:
        |  given Show[Map[?, ?]] with
        |    def show: String = ???
        |  def parse(text: String): Either[?, ?] = ???
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val signatures = definitions.drop(1).map(_.signature)
        val expected = Chunk("given Show[Map[?, ?]]", "def show: String", "def parse(text: String): Either[?, ?]")
        assert(signatures == expected, signatures.toString)

  "extension methods keep their extension clause" in:
    val text =
      """object Syntax:
        |  extension [A](list: List[A])(using Ordering[A])
        |    def largest: A = list.max
        |    def smallest: A
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val actual = definitions.map(definition => (definition.name, definition.kind, definition.signature))
        val expected = Chunk(
          ("Syntax", Kind.Object, "object Syntax"),
          ("Syntax.largest", Kind.Extension, "extension [A](list: List[A])(using Ordering[A]) def largest: A"),
          ("Syntax.smallest", Kind.Extension, "extension [A](list: List[A])(using Ordering[A]) def smallest: A")
        )
        assert(actual == expected, actual.mkString("\n"))

  "an extension method's lines are its own, or the whole extension when it's alone" in:
    val text =
      """object Syntax:
        |  extension (list: List[Int])
        |    def largest: Int =
        |      list.max
        |    end largest
        |    def smallest: Int = list.min
        |  end extension
        |  extension (text: String)
        |    def slug: String = text
        |  end extension
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val actual = definitions.drop(1).map(definition => (definition.name.value, lines(definition)))
        val expected = Chunk(("Syntax.largest", (3, 5)), ("Syntax.smallest", (6, 6)), ("Syntax.slug", (8, 10)))
        assert(actual == expected, actual.mkString("\n"))

  "a lone extension method in braces spans the whole extension" in:
    val text =
      """object Syntax:
        |  extension (number: Int) { def twice: Int = number * 2 }
        |  extension (text: String) {
        |    def slug: String = text
        |  }
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val actual = definitions.drop(1).map(definition => (definition.name.value, lines(definition)))
        val expected = Chunk(("Syntax.twice", (2, 2)), ("Syntax.slug", (3, 5)))
        assert(actual == expected, actual.mkString("\n"))

  "inline methods keep their Scala 3 modifiers" in:
    val text = "object Strings:\n  inline def from(inline text: String): String = text\n"
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val signatures = definitions.drop(1).map(_.signature)
        assert(signatures == Chunk("inline def from(inline text: String): String"), signatures.toString)

  "definitions inside bodies are skipped" in:
    val text =
      """object Outer:
        |  def method: Int =
        |    def local = 1
        |    class Local
        |    local
        |  val value: Int =
        |    val inner = 1
        |    inner
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val names = definitions.map(_.name)
        assert(names == Chunk("Outer", "Outer.method", "Outer.value"), names.toString)

  "a colon body indented like its leading-dot line parses" in:
    val text =
      """class Suite:
        |  "a test".slow
        |    .ignoredOnNativeMac in:
        |    val value = 1
        |    assert(value == 1)
        |
        |  def helper: Int = 1
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val actual = definitions.map(definition => (definition.name, definition.line))
        assert(actual == Chunk(("Suite", SourceLine(1)), ("Suite.helper", SourceLine(7))), actual.toString)

  "scripts and the sbt build are not handled" in:
    val paths = Chunk("src/A.scala", "modules/project/A.scala", "A.sc", "build.sbt", "project/Build.scala")
    val handled = paths.filter(path => Scala3Language.handles(Path(path)))
    assert(handled == Chunk("src/A.scala", "modules/project/A.scala"), handled.toString)

  "a syntax error fails with its position" in:
    Abort
      .run(Scala3Language.outline(path, text = "object A:\n  def broken(: Int = 1\n"))
      .map: result =>
        assert(result.failure.exists(_.message.startsWith("2:14: ")), result.toString)

  "a file Scala 3 rejects parses as Scala 2.13" in:
    Scala3Language
      .outline(path, text = "object Names {\n  def given(enum: Int): Int = enum\n}\n")
      .map: definitions =>
        val signatures = definitions.map(_.signature)
        assert(signatures == Chunk("object Names", "def given(enum: Int): Int"), signatures.toString)

  "a Scala 2.13 file parses with Scala 2.13 syntax only" in:
    val backticked = "object Names {\n  def `given`(`enum`: Int): Int = `enum`\n}\n"
    for
      scala213 <- Scala213Language.outline(path, backticked)
      scala3 <- Scala3Language.outline(path, backticked)
      scala3Only <- Abort.run(Scala213Language.outline(path, text = "enum Color:\n  case Red\n"))
    yield
      val signatures = Chunk(scala213, scala3).map(_.map(_.signature).last)
      assert(signatures == Chunk("def given(enum: Int): Int", "def `given`(`enum`: Int): Int"), signatures.toString)
      assert(scala3Only.isFailure, scala3Only.toString)

  "a Scala 2 file written with -Xsource:3 syntax parses" in:
    val text =
      """import scala.util.Try as Attempt
        |open class Box(val enum: Int) {
        |  infix def plus(other: Box): Box = this
        |}
        |""".stripMargin
    val scala2Dependency = dependency(Artifact("cats-core_2.13"), Present(Version("2.13.0")))
    for
      scala213 <- Scala213Language.outline(path, text)
      scala3 <- Scala3Language.outline(path, text)
      fromDependency <- Abort.get(Scala3Language.outline(scala2Dependency, text))
    yield
      val signatures = Chunk(scala213, scala3, fromDependency).map(_.map(_.signature))
      val expected = Chunk("open class Box(val enum: Int)", "val enum: Int", "infix def plus(other: Box): Box")
      assert(signatures == Chunk.fill(3)(expected), signatures.toString)

  "a file importing an experimental feature parses with future syntax" in:
    val text =
      """import language.experimental.captureChecking
        |trait Iter[+A]:
        |  def it: IterableOnce[A]^
        |""".stripMargin
    Scala3Language
      .outline(path, text)
      .map: definitions =>
        val signatures = definitions.map(_.signature)
        assert(signatures == Chunk("trait Iter[+A]", "def it: IterableOnce[A]^"), signatures.toString)

  "future syntax without an experimental import fails" in:
    Abort
      .run(Scala3Language.outline(path, text = "trait Iter[+A]:\n  def it: IterableOnce[A]^\n"))
      .map: result =>
        assert(result.failure.isDefined, result.toString)

  "a file nested too deeply to parse fails" in:
    val depth = 10000
    val text = s"object A:\n  def deep(value: ${"List[" * depth}Int${"]" * depth}): Int = 1\n"
    Abort
      .run(Scala3Language.outline(path, text))
      .map: result =>
        assert(result.failure.contains(ParseError("nested too deeply")), result.toString)

  "a dependency's artifact picks Scala 2 or Scala 3 syntax" in:
    val scala2 = "object Names {\n  val enum = 1\n}\n"
    val scala3 = "enum Color:\n  case Red\n"
    val cases = Chunk(
      (Artifact("cats-core_2.13"), Present(Version("2.13.0")), scala2),
      (Artifact("sjson-new-core_2.12"), Present(Version("0.9.1")), scala2),
      (Artifact("scala-library"), Present(Version("2.13.18")), scala2),
      (Artifact("scala-reflect"), Present(Version("2.12.21")), scala2),
      (Artifact("scala-library"), Present(Version("3.9.0")), scala3),
      (Artifact("scala-collection-compat_3"), Present(Version("2.12.0")), scala3),
      (Artifact("smithy-models"), Absent, scala3)
    )
    val failed = cases.filter: (artifact, version, text) =>
      Scala3Language.outline(dependency(artifact, version), text).isLeft
    assert(failed.isEmpty, failed.mkString("\n"))

  "Scala 2 signatures print as Scala 2" in:
    val location = dependency(Artifact("scala-reflect"), Present(Version("2.13.18")))
    val outlined = Scala3Language.outline(location, "object Names {\n  def given(enum: Int): Int = enum\n}\n")
    val signatures = outlined.map(_.map(_.signature))
    assert(signatures == Right(Chunk("object Names", "def given(enum: Int): Int")), outlined.toString)

  "a Scala 2.13 signature's parameter names are read per clause" in:
    val signatures = Chunk(
      "def add(value: Int, other: String = \"(,\"): Int",
      "def sorted[A](values: List[A])(implicit ordering: Ordering[A]): List[A]",
      "def this(text: String)",
      "class Box[F[_]] private (val size: Int) extends Named",
      "def empty(): Int",
      "val size: Int",
      "def given(enum: Int): Int",
      "extension (meters: Meters) def value: Double",
      "open class Box(val size: Int)",
      "infix def plus(other: Box): Box"
    ).map(Signature(_))
    val names = signatures.map(Scala213Language.paramNames)
    val expected = Chunk(
      Present(Chunk(Chunk("value", "other"))),
      Present(Chunk(Chunk("values"), Chunk("ordering"))),
      Present(Chunk(Chunk("text"))),
      Present(Chunk(Chunk("size"))),
      Present(Chunk(Chunk.empty)),
      Present(Chunk.empty),
      Present(Chunk(Chunk("enum"))),
      Absent,
      Present(Chunk(Chunk("size"))),
      Present(Chunk(Chunk("other")))
    )
    assert(names == expected, names.toString)

  "a Scala 2.13 signature is private when it, not its class's constructor, is" in:
    val signatures = Chunk(
      "private def add(value: Int): Int",
      "private[this] val hidden: Int",
      "@deprecated(\"old\", \"1.0\") private[scala213] def old: Int",
      "private class Inner(val value: Int)",
      "final case class Id private (value: String)",
      "protected def shared: Int",
      "def this(text: String)"
    ).map(Signature(_))
    val privates = signatures.map(Scala213Language.isPrivate)
    assert(privates == Chunk(true, true, true, true, false, false, false), privates.toString)

  "a Scala 2.13 constructor is private when its class's or its own signature says so" in:
    val signatures = Chunk(
      "final case class Id private (value: String)",
      "class Box private[scala213] (val size: Int)",
      "private class Inner(val value: Int)",
      "private def this(text: String)",
      "def this(text: String)",
      "private def add(value: Int): Int"
    ).map(Signature(_))
    val privates = signatures.map(Scala213Language.isPrivateConstructor)
    assert(privates == Chunk(true, true, false, true, false, false), privates.toString)

  private def dependency(artifact: Artifact, version: Maybe[Version]): Location =
    Location.Dependency(Path("/cache/sources.jar"), artifact, version, JarEntry("Names.scala"))

  private def lines(definition: Definition): (Int, Int) = (definition.lines.first.value, definition.lines.last.value)
end Scala3LanguageTest
