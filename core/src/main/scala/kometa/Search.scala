package kometa

import java.util.Locale
import kyo.*

object Search:
  val DefaultLimit: Int = 50

  private enum Rank:
    case Exact, Prefix, Contains

  /** Case-insensitive. Exact and prefix matches count on the simple or the full name, contains on the full name.
    *
    * @param kinds
    *   empty for every kind
    */
  def apply(
      definitions: Chunk[Definition],
      query: String,
      kinds: Set[Kind],
      limit: Int = DefaultLimit
  ): Chunk[Definition] =
    val needle = query.toLowerCase(Locale.ROOT)
    val ranked =
      for
        definition <- definitions
        if kinds.isEmpty || kinds.contains(definition.kind)
        rank <- rank(definition.name, needle)
      yield (rank, definition)
    ranked.sortBy((rank, _) => rank.ordinal).take(limit).map((_, definition) => definition)

  private def rank(name: String, needle: String): Option[Rank] =
    val fullName = name.toLowerCase(Locale.ROOT)
    val simpleName = fullName.substring(fullName.lastIndexOf('.') + 1)
    if simpleName == needle || fullName == needle then Some(Rank.Exact)
    else if simpleName.startsWith(needle) || fullName.startsWith(needle) then Some(Rank.Prefix)
    else if fullName.contains(needle) then Some(Rank.Contains)
    else None
end Search
