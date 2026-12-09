package kometa.sbt.domain

import kometa.domain.ClassName
import kyo.*

given classNameSchema: Schema[ClassName] = Schema.stringSchema.transform[ClassName](ClassName(_))(_.value)
