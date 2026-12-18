package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] final case class FormatInput(
    @doc(
      "files: the files at paths. all: a workspace's root project, the projects it aggregates and the sbt build files."
    ) scope: String,
    @doc("For scope files. Absolute, or relative to Kometa's working folder.") paths: Chunk[String] = Chunk.empty,
    @doc("For scope all. Name or path of the workspace; omit when there is only one.")
    workspace: Maybe[String] = Absent
) derives Schema
