package kometa.sbt.domain

import kometa.domain.{ ColumnIndex, LineIndex, Position }
import kyo.*

private[sbt] final case class Range(start: Position, end: Position)

private[sbt] object Range:
  given Schema[LineIndex] = Schema.intSchema.transform[LineIndex](LineIndex(_))(_.value)
  given Schema[ColumnIndex] = Schema.intSchema.transform[ColumnIndex](ColumnIndex(_))(_.value)
  given Schema[Position] = Schema.derived
  given Schema[Range] = Schema.derived
