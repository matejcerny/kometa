package kometa.server.domain

import kometa.Search
import kyo.*
import kyo.schema.doc

private[server] final case class SearchTextInput(
    @doc("java.util.regex pattern, case-sensitive; prefix (?i) to ignore case.") pattern: String,
    @doc("Search only this module's dependencies.") module: Maybe[String] = Absent,
    @doc("Max matching lines.") limit: Int = Search.DefaultLimit,
    @doc("Workspace names or paths; empty means all.") workspaces: Chunk[String] = Chunk.empty,
    @doc("Search only this published library, e.g. org.typelevel::cats-core:2.10.0; version optional.")
    artifact: Maybe[String] = Absent
) derives Schema
