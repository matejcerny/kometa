package kometa

import kyo.*

enum Kind derives CanEqual:
  case Class, Trait, Object, Enum, EnumCase, Method, Extension, Val, Var, Type, Given

/** Where a definition's source file is. */
enum Location derives CanEqual:
  /** @param path
    *   relative to the workspace
    */
  case Workspace(path: Path)

  /** @param version
    *   Absent when the jar's path doesn't name one
    * @param entry
    *   the file inside `jar`, e.g. `cats/effect/IO.scala`
    */
  case Dependency(jar: Path, artifact: String, version: Maybe[String], entry: String)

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
