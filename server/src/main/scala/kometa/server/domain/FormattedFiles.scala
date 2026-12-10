package kometa.server.domain

import kometa.domain.{ BuildFailure, Formatted }
import kyo.*

/** One workspace's format run: sbt's outcome, and the given files whose last-modified time changed. */
private[server] final case class FormattedFiles(
    workspace: WorkspaceName,
    outcome: Either[BuildFailure, Formatted],
    changed: Chunk[Path]
)
