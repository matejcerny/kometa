package kometa.sbt.domain

import kyo.*

/** `data` of a build target with `dataKind` "scala". */
private[sbt] final case class ScalaBuildTarget(scalaVersion: String, platform: Int) derives Schema
