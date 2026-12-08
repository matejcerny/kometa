package kometa.sbt.domain

import kyo.*

private[sbt] final case class Diagnostic(range: Range, severity: Maybe[Int] = Absent, message: String) derives Schema
