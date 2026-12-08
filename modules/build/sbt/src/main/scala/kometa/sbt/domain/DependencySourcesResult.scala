package kometa.sbt.domain

import kyo.*

private[sbt] final case class DependencySourcesResult(items: Chunk[DependencySourcesItem]) derives Schema
