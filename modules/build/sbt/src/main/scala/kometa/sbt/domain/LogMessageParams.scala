package kometa.sbt.domain

import kyo.*

/** `type`: 1 error, 2 warning, 3 info, 4 log. */
private[sbt] final case class LogMessageParams(`type`: Int, message: String) derives Schema
