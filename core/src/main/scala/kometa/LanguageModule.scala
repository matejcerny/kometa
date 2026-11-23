package kometa

import kyo.*

final case class ParseError(message: String) derives CanEqual

/** One language's sources. Paths are relative to the workspace. */
trait LanguageModule:
  def handles(path: Path): Boolean
  def outline(path: Path, text: String): Chunk[Definition] < Abort[ParseError]
