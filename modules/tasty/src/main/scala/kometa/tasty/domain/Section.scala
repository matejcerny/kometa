package kometa.tasty.domain

import kyo.*

/** A named part of a `.tasty` file, e.g. `ASTs`; `bytes` excludes its name and length. */
final case class Section(name: String, bytes: Span[Byte])
