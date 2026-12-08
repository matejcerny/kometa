package kometa.server.domain

import kometa.domain.Kind
import kyo.*

private[server] final case class CachedDefinition(name: String, kind: Kind, entry: String, line: Int, signature: String)
    derives Schema
