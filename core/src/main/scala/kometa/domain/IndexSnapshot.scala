package kometa.domain

import kyo.*

final case class IndexSnapshot(definitions: Chunk[Definition], failedFiles: Chunk[FailedFile]) derives CanEqual
