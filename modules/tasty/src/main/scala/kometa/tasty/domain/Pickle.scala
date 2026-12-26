package kometa.tasty.domain

import kyo.*

/** A Scala 2 signature: its format's version, and its symbol table's entries, which refer to each other by index. */
final case class Pickle(major: Int, minor: Int, entries: Chunk[PickleEntry])

enum PickleEntry:
  /** A `TERMname` as stored: symbols' names mangled, e.g. `$colon$colon`, and string constants as written */
  case TermName(stored: String)

  /** A `TYPEname` as stored, mangled */
  case TypeName(stored: String)

  /** An entry of another kind; `bytes` excludes its tag and length. */
  case Other(tag: Int, bytes: Span[Byte])
