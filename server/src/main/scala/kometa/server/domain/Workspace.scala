package kometa.server.domain

import kometa.domain.{ ModuleClasspath, ScalaSources, SourcesJar }
import kometa.{ CommandRunning, Compilation, Formatting, ModuleListing, Reloading, SymbolIndex, Testing }
import kyo.*

/** `name` is the folder name, unique among the workspaces. `listing` answers list-modules, `compilation` the compile
  * tool, `testing` the test tool, `reloading` import-build, `commandRunning` run-command, `formatting` format.
  * `sourcesJars` and `classpaths` are the build's, as last saved until sbt lists them. `buildSources` are its modules'
  * sources, once sbt lists them. `savedSources` are those its last load saved, for inspect only.
  */
final case class Workspace(
    name: WorkspaceName,
    path: Path,
    index: SymbolIndex,
    listing: ModuleListing,
    compilation: Compilation,
    testing: Testing,
    reloading: Reloading,
    commandRunning: CommandRunning,
    formatting: Formatting,
    sourcesJars: AtomicRef[Chunk[SourcesJar]],
    classpaths: AtomicRef[Chunk[ModuleClasspath]],
    buildSources: AtomicRef[Maybe[BuildSources]],
    savedSources: Chunk[ScalaSources]
)
