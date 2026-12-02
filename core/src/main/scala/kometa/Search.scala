package kometa

import java.util.Locale
import kyo.*

object Search:
  val DefaultLimit: Int = 50

  private enum Rank:
    case Exact, Prefix, Contains

  /** Case-insensitive. Exact and prefix matches count on the simple or the full name, contains on the full name. Within
    * each, matching case comes first, then main sources before test sources.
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
        matched <- rank(definition.name.toLowerCase(Locale.ROOT), needle)
      yield
        val matchesCase = rank(definition.name, query).contains(matched)
        ((matched.ordinal, !matchesCase, isTest(definition.path)), definition)
    ranked.sortBy((order, _) => order).take(limit).map((_, definition) => definition)
  end apply

  private def rank(name: String, needle: String): Option[Rank] =
    val simpleName = name.substring(name.lastIndexOf('.') + 1)
    if simpleName == needle || name == needle then Some(Rank.Exact)
    else if simpleName.startsWith(needle) || name.startsWith(needle) then Some(Rank.Prefix)
    else if name.contains(needle) then Some(Rank.Contains)
    else None

  private def isTest(path: Path): Boolean = path.parts.containsSlice(Seq("src", "test"))
end Search
