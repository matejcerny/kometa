package kometa.sbt.domain

import kometa.domain.FileUri
import kyo.*

private[sbt] final case class TextDocumentIdentifier(uri: FileUri) derives Schema
