package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] final case class InspectInput(
    @doc("Simple or fully qualified type or object name, or a member of one, e.g. kyo.Chunk.map.") name: String,
    @doc("Module to inspect; defaults to the first main JVM module with the symbol.") module: Maybe[String] = Absent,
    @doc("Max inherited members, nearest parent first; ignored for a member, which shows every match.") limit: Int = 30,
    @doc("Workspace names or paths; empty means all.") workspaces: Chunk[String] = Chunk.empty,
    @doc("Inspect only this published library, e.g. org.typelevel::cats-core:2.10.0; version optional.")
    artifact: Maybe[String] = Absent
) derives Schema
