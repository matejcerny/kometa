package kometa.sbt.domain

import kyo.*

private[sbt] final case class WorkspaceBuildTargetsResult(targets: Chunk[BuildTarget]) derives Schema
