package kometa.sbt.domain

import kyo.*

private[sbt] final case class SourcesItem(target: BuildTargetId, sources: Chunk[SourceItem]) derives Schema
