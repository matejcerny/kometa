package kometa.sbt.domain

import kyo.*

private[sbt] final case class ActiveServer(uri: String, tokenfilePath: Maybe[String] = Absent) derives Schema
