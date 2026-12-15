package kometa.sbt.domain

import kometa.domain.FileUri
import kyo.*

private[sbt] final case class ScalacOptionsItem(
    target: BuildTargetId,
    classpath: Chunk[FileUri],
    classDirectory: FileUri
) derives Schema
