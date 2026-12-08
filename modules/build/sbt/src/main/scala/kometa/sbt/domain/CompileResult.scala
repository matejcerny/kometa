package kometa.sbt.domain

import kyo.*

/** `statusCode`: 1 compiled, 2 failed, 3 cancelled. */
private[sbt] final case class CompileResult(statusCode: Int) derives Schema
