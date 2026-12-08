package kometa.scala3.domain

import kometa.domain.ParseError

/** @param entry
  *   the file inside the jar, e.g. `cats/effect/IO.scala`
  */
final case class FailedEntry(entry: String, error: ParseError) derives CanEqual
