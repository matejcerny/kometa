package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] final case class ImportBuildInput(@doc("Name or path of the workspace.") workspace: String)
    derives Schema
