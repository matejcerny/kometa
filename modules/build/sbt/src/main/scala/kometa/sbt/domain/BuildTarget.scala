package kometa.sbt.domain

import kyo.*

private[sbt] final case class BuildTarget(
    id: BuildTargetId,
    displayName: Maybe[String] = Absent,
    baseDirectory: Maybe[String] = Absent,
    tags: Chunk[String] = Chunk.empty,
    dataKind: Maybe[String] = Absent,
    data: Maybe[Structure.Value] = Absent
) derives Schema
