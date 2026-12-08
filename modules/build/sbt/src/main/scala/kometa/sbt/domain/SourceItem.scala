package kometa.sbt.domain

import kyo.*

/** `kind`: 1 for a file, 2 for a directory. */
private[sbt] final case class SourceItem(uri: String, kind: Int, generated: Boolean) derives Schema
