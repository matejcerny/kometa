package kometa.server.domain

import kometa.LanguageModule
import kometa.domain.ScalaVersion.Series
import kometa.domain.{ ScalaSources, SourceEntry }
import kometa.scala3.{ Scala213Language, Scala3Language }
import kyo.*

/** The source entries of a loaded build's modules, except the sbt build's. Paths are real paths. */
private[server] final case class BuildSources(modules: Chunk[ScalaSources]):

  /** The entries sbt generates for Scala 3 and 2.13 modules. */
  def generated: Chunk[SourceEntry] =
    modules.filter(_.scalaVersion.series != Series.Unsupported).flatMap(_.entries).filter(_.generated)

  /** Absent when only unsupported modules hold `file`, 2.13 when 2.13 ones do but no Scala 3 one, else Scala 3. */
  def language(file: Path): Maybe[LanguageModule] =
    val holding = modules.filter(_.entries.exists(_.contains(file))).map(_.scalaVersion.series).toSet
    if holding.contains(Series.Scala3) then Present(Scala3Language)
    else if holding.contains(Series.Scala213) then Present(Scala213Language)
    else if holding.contains(Series.Unsupported) then Absent
    else Present(Scala3Language)
