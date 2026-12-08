package kometa.server.domain

import kyo.*

private[server] final case class CachedJar(key: CacheKey, definitions: Chunk[CachedDefinition]) derives Schema
