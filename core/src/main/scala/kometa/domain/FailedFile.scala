package kometa.domain

import kyo.*

/** A file whose last read or parse failed. Its previous definitions stay in the index. */
final case class FailedFile(path: Path, error: ParseError) derives CanEqual
