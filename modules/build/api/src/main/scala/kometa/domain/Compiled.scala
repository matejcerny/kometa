package kometa.domain

import kyo.*

/** `loggedErrors` are the errors sbt logged without a file, such as `-Werror` failing on warnings. */
final case class Compiled(status: CompileStatus, loggedErrors: Chunk[String]) derives CanEqual
