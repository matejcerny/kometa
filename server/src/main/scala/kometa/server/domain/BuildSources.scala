package kometa.server.domain

import kometa.domain.SourceEntry
import kyo.*

/** The source entries of a loaded build's modules, except the sbt build's. Paths are real paths. */
private[server] final case class BuildSources(scala3: Chunk[SourceEntry], scala2: Chunk[SourceEntry]):

  /** Held by a Scala 2 module and by no other. */
  def scala2Only(file: Path): Boolean = scala2.exists(_.contains(file)) && !scala3.exists(_.contains(file))
