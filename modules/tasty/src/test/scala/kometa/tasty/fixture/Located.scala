package kometa.tasty.fixture

/** Members with known lines, read by `PositionsTest`; moving a line breaks it. */
final case class Located(name: String, private val secret: Int):
  def plain: Int = secret

  @deprecated("use plain", "0.1")
  def old: Int = 2

  @scala.deprecated
  val older: Int = 3

  private[tasty] def qualified: Int = 4

  protected def guarded: Int = 5

  private def hidden: Int = 6

  def withDefault(x: Int = 1): Int = x + hidden
end Located

object Located:
  def make(name: String): Located = Located(name, secret = 0)
