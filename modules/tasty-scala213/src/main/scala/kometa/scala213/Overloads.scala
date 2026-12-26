package kometa.scala213

/** Overloads sharing parameter names, a private one between them, a context bound, and a nested companion pair. */
class Overloads(val size: Int) {
  def this(text: String) = this(text.length)
  def this(size: Long) = this(size.toInt)
  def add(value: Int): Int = size + value
  private def add(value: Long): Int = add(value.toInt)
  def add(value: String): Int = add(value.length.toLong)
  def sorted[A: Ordering](values: List[A]): List[A] = values.sorted
  def sorted(values: Array[Int]): Array[Int] = values.sorted
  class Inner(val value: Int)
  object Inner {
    def zero: Inner = new Inner(0)
  }
}

object Overloads {
  def empty: Overloads = new Overloads(0)
}

/** Inherits from a class in the same sources. */
class Sized extends Overloads(1)

/** A private constructor sharing its parameter's name with a public one. */
class Hidden private (value: Int) {
  def this(value: String) = this(value.length)
}
