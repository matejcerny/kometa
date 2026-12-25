package kometa.server.domain

import kometa.domain.{ ModuleId, ScalaSources, ScalaVersion }
import kyo.*

private[server] final case class SavedSources(workspace: String, modules: Chunk[ScalaSources]) derives Schema

private[server] object SavedSources:
  given Schema[Path] = Schema.stringSchema.transform[Path](Path(_))(_.toString)
  given Schema[ModuleId] = Schema.stringSchema.transform[ModuleId](ModuleId(_))(_.value)
  given Schema[ScalaVersion] = Schema.stringSchema.transform[ScalaVersion](ScalaVersion(_))(_.value)
