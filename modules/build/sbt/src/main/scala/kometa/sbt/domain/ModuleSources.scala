package kometa.sbt.domain

import kometa.domain.SourceEntry
import kyo.*

final case class ModuleSources(module: BuildTargetId, entries: Chunk[SourceEntry]) derives CanEqual
