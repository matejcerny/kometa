package kometa.sbt.domain

import kyo.*

private[sbt] final case class OutputPathsResult(items: Chunk[OutputPathsItem]) derives Schema
