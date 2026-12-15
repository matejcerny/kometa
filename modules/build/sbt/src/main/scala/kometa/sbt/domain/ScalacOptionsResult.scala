package kometa.sbt.domain

import kyo.*

private[sbt] final case class ScalacOptionsResult(items: Chunk[ScalacOptionsItem]) derives Schema
