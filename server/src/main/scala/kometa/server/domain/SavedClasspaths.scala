package kometa.server.domain

import kometa.domain.{ ModuleClasspath, ModuleId, ModuleName }
import kyo.*

private[server] final case class SavedClasspaths(workspace: String, modules: Chunk[ModuleClasspath]) derives Schema

private[server] object SavedClasspaths:
  given Schema[Path] = Schema.stringSchema.transform[Path](Path(_))(_.toString)
  given Schema[ModuleId] = Schema.stringSchema.transform[ModuleId](ModuleId(_))(_.value)
  given Schema[ModuleName] = Schema.stringSchema.transform[ModuleName](ModuleName(_))(_.value)
