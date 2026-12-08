package kometa.domain

import kyo.*

/** A dependency's sources jar; `version` is Absent when the jar's path doesn't name one. */
final case class SourcesJar(path: Path, artifact: String, version: Maybe[String]) derives CanEqual
