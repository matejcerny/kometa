package kometa.domain

/** A character offset in a line, 0-based, as in BSP. */
opaque type ColumnIndex = Int

object ColumnIndex:
  def apply(zeroBased: Int): ColumnIndex = zeroBased

  given CanEqual[ColumnIndex, ColumnIndex] = CanEqual.derived

  extension (column: ColumnIndex)
    def value: Int = column
    def oneBased: Int = column + 1
