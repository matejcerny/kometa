package kometa.server.domain

import kometa.domain.Platform
import kyo.*

private[server] final case class Request(target: Target, platform: Maybe[Platform])
