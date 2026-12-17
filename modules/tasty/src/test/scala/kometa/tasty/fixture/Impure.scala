package kometa.tasty.fixture

import scala.language.experimental.captureChecking

/** Extends `scala.ImpureFunction1`, as capture checking reads `A => B`; read by `MembersTest`. */
class Impure extends (Int => String):
  def apply(value: Int): String = value.toString
