package kometa.sbt.domain

import kyo.*

/** BSP's `buildTarget/test` params, the `bspBuildTargetTest` command's argument. */
private[sbt] final case class TestParams(targets: Chunk[BuildTargetId], dataKind: String, data: ScalaTestParams)
    derives Schema
