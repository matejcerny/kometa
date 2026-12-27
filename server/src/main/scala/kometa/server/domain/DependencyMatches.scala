package kometa.server.domain

import kometa.domain.Definition
import kyo.*

/** Definitions found in dependencies, and the lines to show after the results. */
sealed trait DependencyMatches derives CanEqual:
  def definitions: Chunk[Definition]
  def notes: Chunk[String]

object DependencyMatches:
  /** `pending` counts jars still indexing. */
  final case class Found(definitions: Chunk[Definition], pending: Int) extends DependencyMatches:
    def notes: Chunk[String] =
      if pending == 0 then Chunk.empty else Chunk(s"$pending ${if pending == 1 then "jar" else "jars"} still indexing.")

  /** None can be read, for `problem`. */
  final case class Unavailable(problem: DependenciesUnavailable) extends DependencyMatches:
    def definitions: Chunk[Definition] = Chunk.empty
    def notes: Chunk[String] = Chunk(problem.message)
