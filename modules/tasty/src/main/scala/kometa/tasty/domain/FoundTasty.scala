package kometa.tasty.domain

import kyo.*

/** A `.tasty` file found at `entry`, e.g. `kyo/Chunk.tasty`, of `root`, a class folder or jar. */
final case class FoundTasty(root: Path, entry: String, file: TastyFile)
