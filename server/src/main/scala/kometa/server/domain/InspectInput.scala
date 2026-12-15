package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] final case class InspectInput(
    @doc("Full or simple name of a class, trait, object, enum or type, e.g. kyo.Chunk or Chunk.") name: String,
    @doc(
      "Module whose classpath to read, as list-modules shows it; absent for the first main JVM module that has the symbol."
    ) module: Maybe[String] = Absent,
    @doc("Most inherited members to show, nearest parent first.") limit: Int = 30,
    @doc("Names or paths of the workspaces to search, empty for all.") workspaces: Chunk[String] = Chunk.empty
) derives Schema
