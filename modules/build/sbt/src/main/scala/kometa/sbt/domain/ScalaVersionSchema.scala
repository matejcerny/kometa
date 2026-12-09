package kometa.sbt.domain

import kometa.domain.ScalaVersion
import kyo.*

given scalaVersionSchema: Schema[ScalaVersion] = Schema.stringSchema.transform[ScalaVersion](ScalaVersion(_))(_.value)
