package kometa.server.domain

import kyo.*

private[server] final case class SavedList(workspace: String, jars: Chunk[SavedJar]) derives Schema
