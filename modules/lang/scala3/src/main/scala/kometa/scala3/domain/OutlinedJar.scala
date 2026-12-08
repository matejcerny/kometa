package kometa.scala3.domain

import kometa.domain.Definition
import kyo.*

/** A sources jar's definitions; `failures` are the Scala files that didn't parse. */
final case class OutlinedJar(definitions: Chunk[Definition], failures: Chunk[FailedEntry]) derives CanEqual
