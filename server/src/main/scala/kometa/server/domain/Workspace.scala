package kometa.server.domain

import kometa.domain.SourcesJar
import kometa.{ Compilation, ModuleListing, Reloading, SymbolIndex, Testing }
import kyo.*

/** `name` is the folder name, unique among the workspaces. `listing` answers list-modules, `compilation` the compile
  * tool, `testing` the test tool, `reloading` import-build. `sourcesJars` are the build's, as last saved until sbt
  * lists them.
  */
final case class Workspace(
    name: WorkspaceName,
    path: Path,
    index: SymbolIndex,
    listing: ModuleListing,
    compilation: Compilation,
    testing: Testing,
    reloading: Reloading,
    sourcesJars: AtomicRef[Chunk[SourcesJar]]
)
