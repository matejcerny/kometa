package kometa.sbt.domain

import kyo.*

private[sbt] final case class DependencySourcesItem(target: BuildTargetId, sources: Chunk[String]) derives Schema
