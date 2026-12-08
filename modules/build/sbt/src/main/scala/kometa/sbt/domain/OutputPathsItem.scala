package kometa.sbt.domain

import kyo.*

private[sbt] final case class OutputPathsItem(target: BuildTargetId, outputPaths: Chunk[OutputPathItem]) derives Schema
