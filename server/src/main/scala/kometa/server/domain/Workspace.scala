package kometa.server.domain

import kometa.Compilation
import kometa.ModuleListing
import kometa.Reloading
import kometa.SymbolIndex
import kometa.Testing
import kometa.domain.SourcesJar
import kyo.*

/** `name` is the folder name, unique among the workspaces. `listing` answers list-modules, `compilation` the compile
  * tool, `testing` the test tool, `reloading` import-build. `sourcesJars` are the build's, as last saved until sbt
  * lists them.
  */
final case class Workspace(
    name: String,
    path: Path,
    index: SymbolIndex,
    listing: ModuleListing,
    compilation: Compilation,
    testing: Testing,
    reloading: Reloading,
    sourcesJars: AtomicRef[Chunk[SourcesJar]]
)
