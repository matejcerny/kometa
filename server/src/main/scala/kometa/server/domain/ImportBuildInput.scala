package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] final case class ImportBuildInput(
    @doc("Workspace name or path; omit if only one.") workspace: Maybe[String] = Absent
) derives Schema
