package kometa.tasty.fixture

/** Inherited members, read by `MembersTest`. */
trait Base:
  def base: Int = 1
  def shared: Int = 1
  def overloaded(value: Int): Int = value
  def overloaded(value: String): Int = value.length
  protected def guarded: Int = 1
  private def hidden: Int = 1

trait Middle extends Base:
  override def shared: Int = 2
  def middle: Int = 2

class Child extends Middle, Runnable:
  override def overloaded(value: Int): Int = value + 1
  def run(): Unit = ()

trait Encoder[A]:
  def encode(value: A): String = value.toString
  def label(value: A): String = value.toString

trait Codec[B] extends Encoder[B]

class IntCodec extends Codec[Int]:
  override def encode(value: Int): String = value.toString
  def label(value: String): String = value

trait Timer:
  def sleep(duration: scala.concurrent.duration.Duration): Unit = ()
  def rename(to: String): Unit = ()

class JavaTimer extends Timer:
  def sleep(duration: java.time.Duration): Unit = ()
  override def rename(to: java.lang.String): Unit = ()

class Version(val number: Int) extends Ordered[Version]:
  def compare(that: Version): Int = number - that.number

case object Single
