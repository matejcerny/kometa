package kometa.domain

import kyo.*

/** `loggedErrors` are the one-line errors sbt logged, but its failure message. */
final case class Ran(status: CommandStatus, loggedErrors: Chunk[String]) derives CanEqual
