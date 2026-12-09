package kometa.domain

/** A Scala version, e.g. `3.7.1` or `2.13.16`. */
opaque type ScalaVersion = String

object ScalaVersion:
  def apply(value: String): ScalaVersion = value

  given CanEqual[ScalaVersion, ScalaVersion] = CanEqual.derived

  extension (version: ScalaVersion)
    def value: String = version
    def isScala2: Boolean = version.startsWith("2.")
