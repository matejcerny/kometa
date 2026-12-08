package kometa.domain

/** A definition referenceable from outside a method body.
  *
  * @param name
  *   the name it is imported by, e.g. `kometa.DefaultLimit`
  * @param line
  *   1-based
  * @param signature
  *   the declaration without its body, e.g. `def flatMap[B](f: A => IO[B]): IO[B]`
  */
final case class Definition(name: String, kind: Kind, location: Location, line: Int, signature: String) derives CanEqual
