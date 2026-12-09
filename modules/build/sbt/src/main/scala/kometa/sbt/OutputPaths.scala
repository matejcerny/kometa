package kometa.sbt

import kometa.domain.FileUri
import kometa.sbt.domain.OutputPathsResult
import kyo.*

/** sbt's answer to the `bspBuildTargetOutputPaths` command. */
final class OutputPaths private (private val result: OutputPathsResult):

  /** sbt answers each target's `target` folder. */
  def paths: Chunk[Path] = result.items.flatMap(_.outputPaths.flatMap(item => FileUri.toPath(item.uri).toChunk))

object OutputPaths:
  given Schema[OutputPaths] = summon[Schema[OutputPathsResult]].transform(OutputPaths(_))(_.result)
