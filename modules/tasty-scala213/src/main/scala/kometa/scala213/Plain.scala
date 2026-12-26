package kometa.scala213

/** A short signature, with names the compiler stores mangled. */
class Plain {
  def ::(value: Int): Plain = this

  def →(value: Int): Plain = this
}

object Plain {
  class Nested
}
