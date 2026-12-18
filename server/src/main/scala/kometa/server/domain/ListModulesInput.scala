package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] final case class ListModulesInput(
    @doc("Name or path of the workspace; omit when there is only one.") workspace: Maybe[String] = Absent
) derives Schema
