package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] final case class FormatInput(
    @doc("`files`: selected paths; `all`: root project, aggregated projects, and build files.") scope: String,
    @doc("For `files`. Absolute or relative to Kometa's working directory.") paths: Chunk[String] = Chunk.empty,
    @doc("For `all`. Name or path; omit if only one.") workspace: Maybe[String] = Absent
) derives Schema
