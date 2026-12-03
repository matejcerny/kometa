package kometa.bsp

import kometa.Platform
import kyo.*

final case class SourceEntry(path: Path, isDirectory: Boolean, generated: Boolean) derives CanEqual:
  def contains(file: Path): Boolean =
    if isDirectory then file.parts.startsWith(path.parts) && file.parts.size > path.parts.size else file == path

final case class ModuleSources(module: BuildTargetId, entries: Chunk[SourceEntry]) derives CanEqual

object ModuleSources:
  /** The module `file` belongs to. Sources shared across platforms go to the JVM module. */
  def moduleOf(file: Path, modules: Chunk[Module], sources: Chunk[ModuleSources]): Maybe[Module] =
    val owners = sources.filter(_.entries.exists(_.contains(file))).map(_.module).toSet
    val candidates = modules.filter(module => owners.contains(module.id))
    Maybe.fromOption(candidates.find(_.platform == Platform.Jvm).orElse(candidates.headOption))
