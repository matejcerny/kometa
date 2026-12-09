package kometa.server.domain

import kometa.domain.ModuleName

private[server] enum Target:
  case File(path: String)
  case Named(workspace: WorkspaceName, module: ModuleName)
  case All(workspace: WorkspaceName)
