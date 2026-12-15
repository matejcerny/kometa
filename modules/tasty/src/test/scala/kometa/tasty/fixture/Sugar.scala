package kometa.tasty.fixture

import scala.reflect.ClassTag

/** Members whose types print with Scala's sugar, read by `PrinterTest`. */
trait Sugar[F[_]]:
  def function: Int => String
  def nullary: () => String
  def binary: (Int, String) => Boolean
  def curried: Int => String => Boolean
  def higherOrder: (Int => String) => Boolean
  def tupleArgument: ((Int, String)) => Boolean
  def byNameArgument: (=> Int) => String
  def contextFunction: Int ?=> String
  def contextBinary: (Int, String) ?=> Boolean
  def poly: [A] => A => List[A]
  def tuple: (Int, String)
  def nestedTuple: (Int, (String, Boolean))
  def single: Tuple1[Int]
  def consTuple: Int *: String *: EmptyTuple
  def conforms: Int <:< Any
  def intersection: Int & String & Boolean
  def nestedRight: Int & (String & Boolean)
  def mixed: (Int | String) & Boolean
  def functionInUnion: (Int => String) | Boolean
  def lambda: Sugar[[X] =>> Either[String, X]]
  def javaObjects = java.util.Objects.equals
  def usingClause(using ClassTag[Int]): Int
  def namedUsing(using tag: ClassTag[Int]): Int
  def implicitClause(implicit tag: ClassTag[Int]): Int
  def contextBound[A: ClassTag]: A
  def byName(value: => Int): Int
  def repeated(values: Int*): Int
  def repeatedFunction(functions: (Int => String)*): Unit
  def withDefault(value: Int = 1): Int
  def higherKinded[G[_], H[_, _]]: G[Int]
  def boundedHigherKinded[G[X] <: Seq[X]]: G[Int]
end Sugar

object Sugar:
  type Pair = [X] =>> (X, X)

  extension [A](self: List[A]) def second[B](other: B): (A, B) = (self(1), other)

/** A class whose type parameter and constructor print with sugar. */
abstract class Kinded[CC[X] <: Seq[X]](value: CC[Int])(using ClassTag[Int]):
  def first: Int = value.head
  def tag: ClassTag[Int] = summon[ClassTag[Int]]

/** Its parent's type argument is eta-expanded in the `.tasty` file. */
abstract class Listed extends Kinded[List](Nil)
