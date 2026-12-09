package kometa.sbt.domain

import kometa.domain.FileUri
import kyo.*

private[sbt] final case class DependencySourcesItem(target: BuildTargetId, sources: Chunk[FileUri]) derives Schema
