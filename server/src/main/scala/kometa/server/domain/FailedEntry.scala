package kometa.server.domain

import kometa.domain.{ JarEntry, ParseError }

/** @param entry
  *   the file inside the jar, e.g. `cats/effect/IO.scala`
  */
final case class FailedEntry(entry: JarEntry, error: ParseError) derives CanEqual
