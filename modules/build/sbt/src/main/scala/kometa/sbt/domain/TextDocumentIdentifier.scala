package kometa.sbt.domain

import kyo.*

private[sbt] final case class TextDocumentIdentifier(uri: String) derives Schema
