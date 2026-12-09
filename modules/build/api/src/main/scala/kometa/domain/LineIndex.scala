package kometa.domain

/** A line of a source file, 0-based, as in BSP. */
opaque type LineIndex = Int

object LineIndex:
  def apply(zeroBased: Int): LineIndex = zeroBased

  given CanEqual[LineIndex, LineIndex] = CanEqual.derived

  extension (line: LineIndex)
    def value: Int = line
    def oneBased: Int = line + 1
