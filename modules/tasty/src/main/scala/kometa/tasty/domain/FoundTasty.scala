package kometa.tasty.domain

import kyo.*

/** A compiled file found at `entry`, e.g. `kyo/Chunk.tasty`, of `root`, a class folder or jar. */
final case class FoundTasty(root: Path, entry: String, file: CompiledFile)

/** A file holding a class's signature. */
enum CompiledFile:
  case Tasty(file: TastyFile)

  /** A Scala 2.13 class file's signature; `sourceFile` names the file it was compiled from, without its directory. */
  case Scala2(pickle: Pickle, sourceFile: Maybe[String])
