package kometa.server.domain

import kyo.*

/** A cache file is valid only for the jar it was written for, at this size and modified time. */
private[server] final case class CacheKey(outlineVersion: Int, jar: String, sizeBytes: Long, lastModifiedMs: Long)
    derives CanEqual,
      Schema
