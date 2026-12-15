package kometa.tasty.domain

/** @param tooling
  *   the compiler that wrote the file, e.g. `Scala 3.9.0`
  */
final case class TastyHeader(major: Int, minor: Int, experimental: Int, tooling: String) derives CanEqual
