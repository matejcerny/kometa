package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] final case class InspectInput(
    @doc("Simple or fully qualified type or object name.") name: String,
    @doc("Module to inspect; defaults to the first main JVM module with the symbol.") module: Maybe[String] = Absent,
    @doc("Max inherited members, nearest parent first.") limit: Int = 30,
    @doc("Workspace names or paths; empty means all.") workspaces: Chunk[String] = Chunk.empty
) derives Schema
