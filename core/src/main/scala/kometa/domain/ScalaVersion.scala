package kometa.domain

/** A Scala version, e.g. `3.7.1` or `2.13.16`. */
opaque type ScalaVersion = String

object ScalaVersion:
  def apply(value: String): ScalaVersion = value

  given CanEqual[ScalaVersion, ScalaVersion] = CanEqual.derived

  enum Series derives CanEqual:
    case Scala3, Scala213, Unsupported

  extension (version: ScalaVersion)
    def value: String = version

    def series: Series =
      if version.startsWith("3.") then Series.Scala3
      else if version.startsWith("2.13.") then Series.Scala213
      else Series.Unsupported
end ScalaVersion
