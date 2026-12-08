package kometa.domain

import kyo.*

/** `log` is every line sbt logged before the reply. */
final case class Tested(status: TestStatus, log: Chunk[LogLine]) derives CanEqual
