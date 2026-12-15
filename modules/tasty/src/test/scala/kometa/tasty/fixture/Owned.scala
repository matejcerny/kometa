package kometa.tasty.fixture

/** Constructors, overloads, traits and an opaque type, read by `MembersTest`. */
class Owned(val size: Int):
  def this(text: String) = this(text.length)
  private def this(flag: Boolean) = this(if flag then 1 else 0)
  def add(value: Int): Int = size + value
  def add(value: String): Int = size + value.length
  object Nested
  class Inner(val label: String)

object Owned:
  extension (owned: Owned) def doubled: Int = owned.size * 2

trait Plain:
  def run(): Unit

trait WithParams(val name: String)

opaque type Meters = Double

object Meters:
  def apply(value: Double): Meters = value
  extension (meters: Meters) def value: Double = meters
  extension (number: Int) def meters: Meters = number.toDouble
