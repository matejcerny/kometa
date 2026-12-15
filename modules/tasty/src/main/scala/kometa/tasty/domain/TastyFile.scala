package kometa.tasty.domain

import kyo.*

/** A `.tasty` file's header, name table and sections. */
final case class TastyFile(header: TastyHeader, names: Chunk[Name], sections: Chunk[Section])
