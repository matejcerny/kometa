package kometa.tasty

import kometa.domain.ParseError
import kometa.tasty.domain.*
import kyo.*
import kyo.test.*

/** Scala's sugar in printed types and signatures, from `fixture/Sugar.scala`. */
class PrinterTest extends Test[Any]:
  private val sugarFile = "kometa/tasty/fixture/Sugar.tasty"

  "function types print with `=>`, context functions with `?=>`, and poly functions with a type clause" in:
    prints(sugarFile)(
      "def function: Int => String",
      "def nullary: () => String",
      "def binary: (Int, String) => Boolean",
      "def curried: Int => String => Boolean",
      "def higherOrder: (Int => String) => Boolean",
      "def tupleArgument: ((Int, String)) => Boolean",
      "def byNameArgument: (=> Int) => String",
      "def contextFunction: Int ?=> String",
      "def contextBinary: (Int, String) ?=> Boolean",
      "def poly: [A] => A => List[A]"
    )

  "tuples print in parentheses, except `Tuple1`" in:
    prints(sugarFile)(
      "def tuple: (Int, String)",
      "def nestedTuple: (Int, (String, Boolean))",
      "def single: Tuple1[Int]",
      "type Pair[X] = (X, X)"
    )

  "symbolic types print infix, in parentheses unless they chain in their operator's direction" in:
    prints(sugarFile)(
      "def consTuple: Int *: String *: EmptyTuple",
      "def conforms: Int <:< Any",
      "def intersection: Int & String & Boolean",
      "def nestedRight: Int & (String & Boolean)",
      "def mixed: (Int | String) & Boolean",
      "def functionInUnion: (Int => String) | Boolean"
    )

  "`using` clauses leave out the compiler's names, `implicit` clauses keep them" in:
    prints(sugarFile)(
      "def usingClause(using ClassTag[Int]): Int",
      "def namedUsing(using tag: ClassTag[Int]): Int",
      "def implicitClause(implicit tag: ClassTag[Int]): Int",
      "def contextBound[A](using ClassTag[A]): A"
    )

  "by-name, repeated and default parameters" in:
    prints(sugarFile)(
      "def byName(value: => Int): Int",
      "def repeated(values: Int*): Int",
      "def repeatedFunction(functions: (Int => String)*): Unit",
      "def withDefault(value: Int = ...): Int"
    )

  "higher-kinded parameters print with their parameters, and an eta-expanded type lambda as its constructor" in:
    for
      sugar <- printed(sugarFile)
      kinded <- printed("kometa/tasty/fixture/Kinded.tasty")
      listed <- printed("kometa/tasty/fixture/Listed.tasty")
    yield containsAll(sugar ++ kinded ++ listed)(
      "trait Sugar[F[_]] extends Object",
      "def higherKinded[G[_], H[_, _]]: G[Int]",
      "def boundedHigherKinded[G[X] <: Seq[X]]: G[Int]",
      "def lambda: Sugar[[X] =>> Either[String, X]]",
      "abstract class Kinded[CC[X] <: Seq[X]] extends Object",
      "abstract class Listed extends Kinded[List]"
    )

  "constructors print without their class's type parameters, extension methods with their receiver" in:
    for
      sugar <- printed(sugarFile)
      kinded <- printed("kometa/tasty/fixture/Kinded.tasty")
    yield containsAll(sugar ++ kinded)(
      "def this(value: CC[Int])(using ClassTag[Int])",
      "extension [A](self: List[A]) def second[B](other: B): (A, B)"
    )

  "Java's `<FromJavaObject>` prints as `Object`" in:
    prints(sugarFile)(
      "def javaObjects: (Object, Object) => Boolean"
    )

  "an object holding opaque types prints without `opaque`" in:
    prints("kyo/Maybe$package.tasty", "KOMETA_KYO_DATA_JAR")(
      "opaque type Maybe[+A] >: Absent | Present[A]",
      "object Maybe extends Object"
    )

  "match types print their wildcards as `_`" in:
    prints("scala/Tuple.tasty", "KOMETA_SCALA_LIBRARY_JAR")(
      "type Head[X <: Tuple] = X match { case x *: _ => x }"
    )

  private def prints(entry: String, variable: String = "KOMETA_TASTY_TEST_CLASSES")(expected: String*)(using
      Frame,
      AssertScope
  ): Unit < (Sync & Abort[FileSystemException | ParseError]) =
    printed(entry, variable).map(containsAll(_)(expected*))

  private def containsAll(printed: Chunk[String])(expected: String*)(using Frame, AssertScope): Unit =
    val missing = expected.filterNot(printed.contains)
    assert(missing.isEmpty, s"missing:\n${missing.mkString("\n")}\nprinted:\n${printed.mkString("\n")}")

  /** Every definition in `entry` of the class folder or jar at `variable`, nested ones included. */
  private def printed(entry: String, variable: String = "KOMETA_TASTY_TEST_CLASSES")(using
      Frame,
      AssertScope
  ): Chunk[String] < (Sync & Abort[FileSystemException | ParseError]) =
    for
      root <- System.env[String](variable).map(_.fold(fail(s"$variable isn't set"))(Path(_)))
      file <- Tasty.read(root, entry)
    yield
      val packages =
        Definitions.read(file.getOrElse(fail(s"$entry is missing"))).fold(error => fail(error.message), identity)
      def withNested(member: Member): Chunk[Member] = member match
        case cls: Member.Class => cls +: cls.members.flatMap(withNested)
        case other             => Chunk(other)
      packages.flatMap(_.members).flatMap(withNested).map(Printer.member)
end PrinterTest
