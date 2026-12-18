package kometa.server.domain

import kometa.domain.ModuleName
import kyo.Maybe

private[server] enum Target:
  case File(path: String)
  case Named(workspace: Maybe[String], module: ModuleName)
  case All(workspace: Maybe[String])
