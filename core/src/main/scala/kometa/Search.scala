package kometa

import java.util.Locale
import kometa.domain.{ Definition, Kind, Location }
import kyo.*

object Search:
  val DefaultLimit: Int = 50

  private enum Rank:
    case Exact, Prefix, Contains

  /** Case-insensitive. Exact and prefix matches count on the simple or the full name, contains on the full name, or on
    * the simple name for a dependency's definition. Within each, matching case comes first, then main sources, test
    * sources and dependencies.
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
        matched <- rank(definition.name.value.toLowerCase(Locale.ROOT), needle, definition.location)
      yield
        val matchesCase = rank(definition.name.value, query, definition.location).contains(matched)
        ((matched.ordinal, !matchesCase, origin(definition.location)), definition)
    ranked.sortBy((order, _) => order).take(limit).map((_, definition) => definition)
  end apply

  private def rank(name: String, needle: String, location: Location): Option[Rank] =
    val simpleName = name.substring(name.lastIndexOf('.') + 1)
    // Otherwise `IO` matches every definition under `fs2.io`.
    val containsIn = location match
      case _: Location.Workspace  => name
      case _: Location.Dependency => simpleName
    if simpleName == needle || name == needle then Some(Rank.Exact)
    else if simpleName.startsWith(needle) || name.startsWith(needle) then Some(Rank.Prefix)
    else if containsIn.contains(needle) then Some(Rank.Contains)
    else None

  /** Main sources 0, test sources 1, dependencies 2. */
  private def origin(location: Location): Int = location match
    case Location.Workspace(path) => if path.parts.containsSlice(Seq("src", "test")) then 1 else 0
    case _: Location.Dependency   => 2
end Search
