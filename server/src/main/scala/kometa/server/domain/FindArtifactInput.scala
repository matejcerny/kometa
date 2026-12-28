package kometa.server.domain

import kyo.*
import kyo.schema.doc

private[server] final case class FindArtifactInput(
    @doc(
      "In cs syntax: org.typ for orgs, org.typelevel: for its names, org.typelevel::cats-core for versions; :: adds _3."
    ) query: String,
    @doc("Module whose Scala version and platform replace _3, e.g. _2.13 or _2.12_1.0 for the sbt build.")
    module: Maybe[String] = Absent,
    @doc("Name or path, for module when there are several; also limits the versions in use shown.")
    workspace: Maybe[String] = Absent
) derives Schema
