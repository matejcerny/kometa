package kometa.server.domain

import kometa.domain.{ Artifact, Version }
import kyo.*

private[server] final case class SavedJar(path: String, artifact: Artifact, version: Maybe[Version]) derives Schema

private[server] object SavedJar:
  given Schema[Artifact] = Schema.stringSchema.transform[Artifact](Artifact(_))(_.value)
  given Schema[Version] = Schema.stringSchema.transform[Version](Version(_))(_.value)
