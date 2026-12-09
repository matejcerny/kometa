package kometa.server.domain

import kometa.domain.{ GitFailed, IndexSnapshot }
import kyo.*

/** A searched workspace's snapshot, or why its files could not be listed. */
private[server] final case class Indexed(name: WorkspaceName, root: Path, snapshot: Either[GitFailed, IndexSnapshot])
