package kometa.sbt.domain

import kyo.*

/** `id` is the request ID of the `sbt/exec` to cancel. */
private[sbt] final case class CancelRequestParams(id: String) derives Schema

private[sbt] object CancelRequestParams:
  /** sbt matches other IDs against every connection's running command. */
  val ownCommand: CancelRequestParams = CancelRequestParams("__CancelAll")
