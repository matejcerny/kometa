package kometa.sbt.domain

import kyo.*

/** Params of `build/taskStart`, `build/taskProgress` and `build/taskFinish`. */
private[sbt] final case class TaskParams(message: Maybe[String] = Absent) derives Schema
