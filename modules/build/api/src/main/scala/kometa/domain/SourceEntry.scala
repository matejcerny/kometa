package kometa.domain

import kyo.*

/** A source file, or a folder of them; `generated` marks those sbt generates. */
final case class SourceEntry(path: Path, isDirectory: Boolean, generated: Boolean) derives CanEqual:
  def contains(file: Path): Boolean =
    if isDirectory then file.parts.startsWith(path.parts) && file.parts.size > path.parts.size else file == path
