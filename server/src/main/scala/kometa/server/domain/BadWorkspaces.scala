package kometa.server.domain

import kyo.*

/** One line per problem, across every workspace given. */
final case class BadWorkspaces(problems: Chunk[String]) derives CanEqual
