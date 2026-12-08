package kometa.sbt.domain

import kyo.*

private[sbt] final case class ExecParams(commandLine: String) derives Schema
