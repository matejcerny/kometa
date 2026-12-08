package kometa.server.domain

import kometa.Search
import kyo.*
import kyo.schema.doc

private[server] final case class FindSymbolInput(
    @doc(
      "Case-insensitive name; exact matches first, then prefix, then contains, each with matching case first, then main sources, test sources and dependencies. In dependencies, contains matches the simple name only."
    ) query: String,
    @doc(
      "Kinds to keep, empty for all: class, trait, object, enum, enumcase, method, extension, val, var, type, given."
    ) kinds: Chunk[String] = Chunk.empty,
    @doc("Most hits to return.") limit: Int = Search.DefaultLimit,
    @doc("Names or paths of the workspaces to search, empty for all.") workspaces: Chunk[String] = Chunk.empty
) derives Schema
