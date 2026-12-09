package kometa.sbt.domain

import kometa.domain.FileUri
import kyo.*

private[sbt] final case class OutputPathItem(uri: FileUri) derives Schema
