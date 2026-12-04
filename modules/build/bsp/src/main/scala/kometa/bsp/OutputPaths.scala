package kometa.bsp

import kometa.bsp.Protocol.*
import kyo.*

/** sbt's answer to `buildTarget/outputPaths`, or to the `bspBuildTargetOutputPaths` command on its own socket. */
final class OutputPaths private (private val result: OutputPathsResult):

  /** sbt answers each target's `target` folder. */
  def paths: Chunk[Path] = result.items.flatMap(_.outputPaths.flatMap(item => FileUri.toPath(item.uri).toChunk))

object OutputPaths:
  given Schema[OutputPaths] = summon[Schema[OutputPathsResult]].transform(OutputPaths(_))(_.result)
