package kometa.server.domain

import kyo.*

private[server] enum FormatTarget derives CanEqual:
  case Files(paths: Chunk[String])
  case All(workspace: Maybe[String])
