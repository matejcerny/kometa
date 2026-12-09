package kometa.sbt

import kometa.domain.{ FileUri, SourcesJar }
import kometa.sbt.domain.DependencySourcesResult
import kyo.*

/** sbt's answer to the `bspBuildTargetDependencySources` command. */
final class DependencySourcesAnswer private (private val result: DependencySourcesResult):

  /** Each jar once, though several targets share it. */
  def jars: Chunk[SourcesJar] =
    result.items.flatMap(_.sources.flatMap(FileUri.toPath(_).toChunk)).distinct.map(SourcesJarPath.parse)

object DependencySourcesAnswer:
  given Schema[DependencySourcesAnswer] =
    summon[Schema[DependencySourcesResult]].transform(DependencySourcesAnswer(_))(_.result)
