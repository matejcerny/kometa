package kometa.domain

import kyo.*

/** A module's compiled classes: its own in `classFolder`, and what it compiles against in `classpath`, in order. */
final case class ModuleClasspath(module: Module, classFolder: Path, classpath: Chunk[Path]) derives CanEqual
