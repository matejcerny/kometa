package kometa.sbt.domain

import kyo.*

private[sbt] final case class ScalaTestParams(testClasses: Chunk[TestClasses]) derives Schema
