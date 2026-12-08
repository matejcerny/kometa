package kometa.server.domain

import kyo.*

private[server] final case class Cancelled(requestId: JsonRpcId) derives Schema
