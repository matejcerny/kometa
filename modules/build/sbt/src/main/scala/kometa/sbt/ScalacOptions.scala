package kometa.sbt

import kometa.domain.{ FileUri, Module, ModuleClasspath }
import kometa.sbt.domain.ScalacOptionsResult
import kyo.*

/** sbt's answer to the `bspBuildTargetScalacOptions` command. */
final class ScalacOptions private (private val result: ScalacOptionsResult):

  /** Each of `modules` sbt answered for, in their order; entries other than files are dropped. */
  def classpaths(modules: Chunk[Module]): Chunk[ModuleClasspath] =
    modules.flatMap: module =>
      Maybe
        .fromOption(result.items.find(_.target.uri == module.id.value))
        .flatMap: item =>
          FileUri
            .toPath(item.classDirectory)
            .map(folder => ModuleClasspath(module, folder, item.classpath.flatMap(FileUri.toPath(_).toChunk)))
        .toChunk

object ScalacOptions:
  given Schema[ScalacOptions] = summon[Schema[ScalacOptionsResult]].transform(ScalacOptions(_))(_.result)
