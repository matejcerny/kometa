package kometa.sbt.domain

import kometa.domain.ScalaVersion
import kyo.*

/** `data` of a build target with `dataKind` "scala". */
private[sbt] final case class ScalaBuildTarget(scalaVersion: ScalaVersion, platform: Int) derives Schema
