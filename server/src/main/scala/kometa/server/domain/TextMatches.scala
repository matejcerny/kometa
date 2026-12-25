package kometa.server.domain

import kyo.*

/** The first lines matching a text search, and how many more lines matched. */
final case class TextMatches(matches: Chunk[TextMatch], more: Int) derives CanEqual
