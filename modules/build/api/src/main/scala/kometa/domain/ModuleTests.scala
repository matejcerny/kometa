package kometa.domain

import kyo.*

/** The test classes to run in `module`, `*` for all. */
final case class ModuleTests(module: ModuleId, classes: Chunk[String]) derives CanEqual
