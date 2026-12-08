package kometa.sbt.domain

import kometa.domain.Position
import kyo.*

private[sbt] final case class Range(start: Position, end: Position)

private[sbt] object Range:
  given Schema[Position] = Schema.derived
  given Schema[Range] = Schema.derived
