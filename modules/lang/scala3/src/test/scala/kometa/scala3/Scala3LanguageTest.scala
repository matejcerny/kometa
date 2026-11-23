package kometa.scala3

import kometa.*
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
        val expected = Chunk(Definition("parse", Kind.Method, path, line = 3, signature))
        assert(definitions == expected, definitions.toString)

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

  "a syntax error fails with its position" in:
    Abort
      .run(Scala3Language.outline(path, text = "object A:\n  def broken(: Int = 1\n"))
      .map: result =>
        assert(result.failure.exists(_.message.startsWith("2:14: ")), result.toString)
end Scala3LanguageTest
