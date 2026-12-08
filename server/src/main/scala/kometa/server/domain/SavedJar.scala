package kometa.server.domain

import kyo.*

private[server] final case class SavedJar(path: String, artifact: String, version: Maybe[String]) derives Schema
