package kometa.domain

/** A line of a source file, 1-based. */
opaque type SourceLine = Int

object SourceLine:
  def apply(oneBased: Int): SourceLine = oneBased

  given CanEqual[SourceLine, SourceLine] = CanEqual.derived

  extension (line: SourceLine) def value: Int = line
