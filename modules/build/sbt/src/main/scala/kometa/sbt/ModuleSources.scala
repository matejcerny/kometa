package kometa.sbt

import kometa.domain.{ ModuleId, Platform, ScalaSources }
import kometa.sbt.domain.Target
import kyo.*

object ModuleSources:
  /** The module `file` belongs to. Sources shared across platforms go to the JVM module. */
  def moduleOf(file: Path, modules: Chunk[Target], sources: Chunk[domain.ModuleSources]): Maybe[Target] =
    val owners = sources.filter(_.entries.exists(_.contains(file))).map(_.module).toSet
    val candidates = modules.filter(module => owners.contains(module.id))
    Maybe.fromOption(candidates.find(_.platform == Platform.Jvm).orElse(candidates.headOption))

  /** Each of `modules`' sources, with its Scala version. */
  def scalaSources(modules: Chunk[Target], sources: Chunk[domain.ModuleSources]): Chunk[ScalaSources] =
    val versions = modules.map(module => module.id -> module.scalaVersion).toMap
    sources.flatMap: item =>
      Chunk.from(versions.get(item.module)).map(ScalaSources(ModuleId(item.module.uri), _, item.entries))
