package kometa.server.domain

import kyo.*

/** A cache file is valid only for the jar it was written for, at this size and modified time. */
private[server] final case class CacheKey(
    outlineVersion: OutlineVersion,
    jar: String,
    sizeBytes: SizeBytes,
    lastModifiedMs: ModifiedMs
) derives CanEqual,
      Schema

private[server] object CacheKey:
  given Schema[OutlineVersion] = Schema.intSchema.transform[OutlineVersion](OutlineVersion(_))(_.value)
  given Schema[SizeBytes] = Schema.longSchema.transform[SizeBytes](SizeBytes(_))(_.value)
  given Schema[ModifiedMs] = Schema.longSchema.transform[ModifiedMs](ModifiedMs(_))(_.value)
