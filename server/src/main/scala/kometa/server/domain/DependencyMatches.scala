package kometa.server.domain

import kometa.domain.Definition
import kyo.*

/** `pending` counts jars still indexing. */
final case class DependencyMatches(definitions: Chunk[Definition], pending: Int) derives CanEqual
