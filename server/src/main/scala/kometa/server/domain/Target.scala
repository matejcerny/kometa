package kometa.server.domain

private[server] enum Target:
  case File(path: String)
  case Named(workspace: String, module: String)
  case All(workspace: String)
