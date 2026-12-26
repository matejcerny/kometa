package kometa.scala213

import scala.language.experimental.macros

/** An abstract generic class, with variance, a higher-kinded parameter, and members of each kind. */
abstract class Shapes[+A, -B, F[_]](val size: Int, label: String) {
  val fixed: Int = 1
  var counter: Int = 0
  lazy val cached: String = label
  private[this] val hidden: Int = 2
  private[scala213] def packagePrivate: Int = hidden
  protected[scala213] def packageProtected: Int = 3
  protected def plainProtected: Int = 4
  def first: A
  def consume(value: B): Unit
  def wrapped: F[Int]
  def nullary: Int
  def empty(): Int
  def text: String
  def sorted(value: Int)(implicit ordering: Ordering[Int]): Int = value
  def defaulted(value: Int = 1, other: String = "x"): Int = value
  def byName(value: => Int): Int = value
  def repeated(values: Int*): Int = values.size
  def self: this.type = this
  def companion: Shapes.type = Shapes
  def bounded[H[X] <: Seq[X]](values: H[Int]): H[Int] = values
  def poly[C](value: C): C = value
  def inner: Shapes.Inner.type = Shapes.Inner
  def structural: AnyRef { def x: Int }

  class Nested(val value: A)
}

object Shapes {
  object Inner {
    def answer: Int = 42
  }

  def constant: Int = macro Macros.constant
}

/** A trait with a self type and an initializer. */
trait Codec[A] { self: Shapes[A, A, List] =>
  val initialized: Int = 1

  def encode(value: A): String
}

sealed trait Color

case class Rgb(red: Int, green: Int = 0) extends Color

case object Black extends Color

/** A value class, whose companion has `$extension` methods. */
class Meters(val value: Double) extends AnyVal {
  def plus(other: Meters): Meters = new Meters(value + other.value)
}
