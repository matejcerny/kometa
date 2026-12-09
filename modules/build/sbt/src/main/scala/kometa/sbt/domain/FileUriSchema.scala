package kometa.sbt.domain

import kometa.domain.FileUri
import kyo.*

given fileUriSchema: Schema[FileUri] = Schema.stringSchema.transform[FileUri](FileUri(_))(_.value)
