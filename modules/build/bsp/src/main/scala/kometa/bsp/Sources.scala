package kometa.bsp

import kometa.SourceEntry
import kometa.bsp.Protocol.*
import kyo.*

/** sbt's answer to `buildTarget/sources`, or to the `bspBuildTargetSources` command on its own socket. */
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
