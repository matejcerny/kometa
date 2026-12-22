package kometa.domain

/** A definition referenceable from outside a method body.
  *
  * @param name
  *   the name it is imported by, e.g. `kometa.DefaultLimit`
  * @param line
  *   the name's, 1-based
  * @param lines
  *   its whole statement, or a constructor field's parameter, from annotations to any `end` marker
  * @param signature
  *   the declaration without its body, e.g. `def flatMap[B](f: A => IO[B]): IO[B]`
  */
final case class Definition(
    name: DefinitionName,
    kind: Kind,
    location: Location,
    line: SourceLine,
    lines: LineRange,
    signature: Signature
) derives CanEqual
