package kometa.domain

/** A dependency's version, e.g. `3.7.1`. */
opaque type Version = String

object Version:
  def apply(value: String): Version = value

  given CanEqual[Version, Version] = CanEqual.derived

  extension (version: Version) def value: String = version
