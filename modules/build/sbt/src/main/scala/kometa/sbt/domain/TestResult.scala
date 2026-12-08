package kometa.sbt.domain

import kyo.*

/** `statusCode`: 1 passed, 2 failed, 3 cancelled. */
private[sbt] final case class TestResult(statusCode: Int) derives Schema
