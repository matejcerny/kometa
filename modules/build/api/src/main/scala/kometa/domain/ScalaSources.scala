package kometa.domain

import kyo.*

/** A module's source entries, with its Scala version. */
final case class ScalaSources(module: ModuleId, scalaVersion: ScalaVersion, entries: Chunk[SourceEntry])
    derives CanEqual
