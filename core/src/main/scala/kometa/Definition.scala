package kometa

import kyo.*

enum Kind derives CanEqual:
  case Class, Trait, Object, Enum, EnumCase, Method, Extension, Val, Var, Type, Given

/** A definition referenceable from outside a method body.
  *
  * @param name
  *   the name it is imported by, e.g. `kometa.DefaultLimit`
  * @param path
  *   relative to the workspace
  * @param line
  *   1-based
  * @param signature
  *   the declaration without its body, e.g. `def flatMap[B](f: A => IO[B]): IO[B]`
  */
final case class Definition(name: String, kind: Kind, path: Path, line: Int, signature: String) derives CanEqual
