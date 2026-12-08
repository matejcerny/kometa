package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] final case class ListModulesInput(@doc("Name or path of the workspace.") workspace: String)
    derives Schema
