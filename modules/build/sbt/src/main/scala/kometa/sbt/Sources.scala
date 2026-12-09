package kometa.sbt

import kometa.domain.{ FileUri, SourceEntry }
import kometa.sbt.domain.{ ModuleSources, SourcesResult }
import kyo.*

/** sbt's answer to the `bspBuildTargetSources` command. */
final class Sources private (private val result: SourcesResult):

  /** Each target's file sources; other URIs, such as jars, are dropped. */
  def items: Chunk[ModuleSources] =
    result.items.map: item =>
      ModuleSources(
        item.target,
        item.sources.flatMap: source =>
          FileUri
            .toPath(source.uri)
            .map(path => SourceEntry(path, isDirectory = source.kind == 2, generated = source.generated))
            .toChunk
      )

object Sources:
  given Schema[Sources] = summon[Schema[SourcesResult]].transform(Sources(_))(_.result)
