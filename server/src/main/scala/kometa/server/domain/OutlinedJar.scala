package kometa.server.domain

import kometa.domain.Definition
import kyo.*

/** A sources jar's definitions; `failures` are the Scala and Java files that didn't parse. */
final case class OutlinedJar(definitions: Chunk[Definition], failures: Chunk[FailedEntry]) derives CanEqual
