package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] final case class RunCommandInput(
    @doc("Name or path of the workspace; omit when there is only one.") workspace: Maybe[String] = Absent,
    @doc("The command line as typed at sbt's prompt, e.g. validate or lib/doc; lib/package.") command: String,
    @doc("Most messages to show, errors first.") limit: Int = BuildToolInput.DefaultLimit,
    @doc("Show messages in full instead of cut at 2,000 characters.") fullMessages: Boolean = false
) derives Schema
