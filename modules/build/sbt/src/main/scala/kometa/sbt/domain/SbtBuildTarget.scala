package kometa.sbt.domain

import kyo.*

/** `data` of a build target with `dataKind` "sbt". */
private[sbt] final case class SbtBuildTarget(scalaBuildTarget: ScalaBuildTarget) derives Schema
