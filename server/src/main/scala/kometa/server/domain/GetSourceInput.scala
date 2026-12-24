package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] final case class GetSourceInput(
    @doc("Simple or fully qualified name, e.g. kyo.Chunk.map.") name: String,
    @doc("Module whose dependency version to show; defaults to the first main JVM module with the symbol.")
    module: Maybe[String] = Absent,
    @doc("Max lines per definition.") limit: Int = 100,
    @doc("Workspace names or paths; empty means all.") workspaces: Chunk[String] = Chunk.empty,
    @doc("Include the Scaladoc.") docs: Boolean = false,
    @doc("Read only this published library, e.g. org.typelevel::cats-core:2.10.0; version optional.")
    artifact: Maybe[String] = Absent
) derives Schema
