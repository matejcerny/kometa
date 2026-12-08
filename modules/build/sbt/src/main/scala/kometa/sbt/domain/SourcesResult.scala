package kometa.sbt.domain

import kyo.*

private[sbt] final case class SourcesResult(items: Chunk[SourcesItem]) derives Schema
