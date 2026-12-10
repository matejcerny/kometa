package kometa.domain

import kyo.*

/** `loggedErrors` are the one-line errors sbt logged, but its failure message. */
final case class Formatted(status: FormatStatus, loggedErrors: Chunk[String]) derives CanEqual
