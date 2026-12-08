package kometa.sbt.domain

import kyo.*

private[sbt] final case class InitializationOptions(token: Maybe[String], skipAnalysis: Boolean)

private[sbt] object InitializationOptions:
  given Schema[InitializationOptions] = Schema[InitializationOptions].omitNone
