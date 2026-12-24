package kometa.server.domain

import kometa.domain.{ Location, SourceLine }

/** A line matching a text search, whose first match starts at `matchStart` in `text`. */
final case class TextMatch(location: Location.Dependency, line: SourceLine, text: String, matchStart: Int)
    derives CanEqual
