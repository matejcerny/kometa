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
  def widen[C >: A](values: List[A] | Option[A & C]): this.type = this
  def first(pair: { def first: A }): A match
    case Int => A
  = ???
  type Pair = [X] =>> (A, X)

trait Codec[B] extends Encoder[B]

class IntCodec extends Codec[Int]:
  override def encode(value: Int): String = value.toString
  def label(value: String): String = value

trait Timer:
  def sleep(duration: scala.concurrent.duration.Duration): Unit = ()
  def rename(to: String): Unit = ()
  def schedule(task: Object { type A = Int; type B = String }): Unit = ()

class JavaTimer extends Timer:
  def sleep(duration: java.time.Duration): Unit = ()
  override def rename(to: java.lang.String): Unit = ()
  override def schedule(task: Object { type B = String; type A = Int }): Unit = ()

class Version(val number: Int) extends Ordered[Version]:
  def compare(that: Version): Int = number - that.number

trait Mapper[A]:
  def mapped[B, B1](f: A => B, g: B => B1): List[B1] = Nil
  def shadowed[A](value: A): A = value
  type Pair[B] = (A, B)
  trait Paired[B] extends Mapper[(A, B)]

class Box[A, B] extends Mapper[Map[A, B]]

trait Shown:
  override def toString: String = "shown"
  def size: Int = 0

class Sized(size: Int) extends Shown:
  override def toString(): String = size.toString

case object Single

trait Fluent:
  def next: this.type = this

object Item extends Fluent:
  def self: this.type = this

trait Outer:
  trait Inner:
    def inner: Int = 1

trait Sub extends Outer:
  class FromAncestor extends Inner

object Builders extends BuilderImpl:
  trait Source:
    def source: Int = 1

trait BuilderImpl:
  self: Builders.type =>
  class FromSelf extends Source

trait Nests:
  trait Nested:
    def nested: Int = 1

object Companion extends Nests

trait Companion extends Companion.Nested
