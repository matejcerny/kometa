package kometa.sbt.domain

import kyo.*

private[sbt] final case class Initialize(initializationOptions: InitializationOptions) derives Schema
