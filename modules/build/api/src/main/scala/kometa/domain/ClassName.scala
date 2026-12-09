package kometa.domain

/** A test class, as sbt names it, e.g. `kometa.AlphaTest`. */
opaque type ClassName = String

object ClassName:
  def apply(value: String): ClassName = value

  /** Every test class of a module. */
  val All: ClassName = "*"

  given CanEqual[ClassName, ClassName] = CanEqual.derived

  extension (name: ClassName) def value: String = name
