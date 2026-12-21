package kometa.domain

/** Lines `first` to `last` of a source file, both included. */
final case class LineRange(first: SourceLine, last: SourceLine) derives CanEqual
