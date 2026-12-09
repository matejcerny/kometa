package kometa.sbt.domain

import kometa.domain.FileUri
import kyo.*

/** `kind`: 1 for a file, 2 for a directory. */
private[sbt] final case class SourceItem(uri: FileUri, kind: Int, generated: Boolean) derives Schema
