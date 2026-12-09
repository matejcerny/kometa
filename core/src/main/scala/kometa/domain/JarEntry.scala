package kometa.domain

/** A file's path inside a jar, e.g. `cats/effect/IO.scala`. */
opaque type JarEntry = String

object JarEntry:
  def apply(value: String): JarEntry = value

  given CanEqual[JarEntry, JarEntry] = CanEqual.derived

  extension (entry: JarEntry) def value: String = entry
