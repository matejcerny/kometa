package kometa.server.domain

import kometa.Search
import kyo.*
import kyo.schema.doc

private[server] final case class FindSymbolInput(
    @doc("Case-insensitive: exact, prefix, then substring. Dependency substring matches use simple names.")
    query: String,
    @doc("Empty means all: class, trait, object, enum, enumcase, method, extension, val, var, type, given.")
    kinds: Chunk[String] = Chunk.empty,
    @doc("Max matches.") limit: Int = Search.DefaultLimit,
    @doc("Workspace names or paths; empty means all.") workspaces: Chunk[String] = Chunk.empty
) derives Schema
