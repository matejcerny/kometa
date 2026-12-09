package kometa.domain

import kyo.*

/** Where a definition's source file is. */
enum Location derives CanEqual:
  /** @param path
    *   relative to the workspace
    */
  case Workspace(path: Path)

  /** @param version
    *   Absent when the jar's path doesn't name one
    * @param entry
    *   the file inside `jar`, e.g. `cats/effect/IO.scala`
    */
  case Dependency(jar: Path, artifact: Artifact, version: Maybe[Version], entry: JarEntry)
