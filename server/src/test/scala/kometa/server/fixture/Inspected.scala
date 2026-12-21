package kometa.server.fixture

/** Read from its `.tasty` file by `InspectTest`. */
trait Named:
  def name: String
  def greeting: String = s"Hi $name"

class Inspected(val size: Int) extends Named:
  def this(text: String) = this(text.length)
  def name: String = hidden
  def twice = size * 2
  def add(value: Int): Int = size + value
  def add(value: String): Int = size + value.length
  @deprecated("use add", "1.0") def plus(value: Int): Int = add(value)
  private val hidden = "inspected"

object Inspected:
  def empty: Inspected = Inspected(0)

/** Has compiler-generated members. */
final case class Entry(key: String)

trait Parent:
  object Nested

class Child extends Parent
