package kometa.domain

import kyo.*

/** The test classes to run in `module`, `ClassName.All` for all. */
final case class ModuleTests(module: ModuleId, classes: Chunk[ClassName]) derives CanEqual
