package kometa.sbt.domain

import kyo.*

final case class BuildTargetId(uri: String) derives Schema, CanEqual
