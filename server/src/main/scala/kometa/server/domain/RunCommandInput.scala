package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] final case class RunCommandInput(
    @doc("Workspace name or path; omit if only one.") workspace: Maybe[String] = Absent,
    @doc("sbt prompt syntax, e.g. `lib/doc; lib/package`.") command: String,
    @doc("Max messages, errors first.") limit: Int = BuildToolInput.DefaultLimit,
    @doc("Disable 2,000-character truncation.") fullMessages: Boolean = false
) derives Schema
