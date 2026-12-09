package kometa.domain

import kyo.*

/** A module's source entries, with its Scala version. */
final case class ScalaSources(scalaVersion: ScalaVersion, entries: Chunk[SourceEntry]) derives CanEqual
