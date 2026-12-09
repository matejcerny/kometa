package kometa.domain

final case class Position(line: LineIndex, character: ColumnIndex) derives CanEqual
