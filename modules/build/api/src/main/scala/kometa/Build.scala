package kometa

import kometa.domain.{
  BuildFailure,
  Compiled,
  FileDiagnostics,
  Formatted,
  LogLine,
  Module,
  ModuleClasspath,
  ModuleId,
  ModuleTests,
  Platform,
  Ran,
  SourcesJar,
  Tested
}
import kyo.*

/** What list-modules asks a workspace's build. */
trait ModuleListing:
  def modules(using Frame): Chunk[Module] < (Async & Abort[BuildFailure])

/** What find-symbol asks a workspace's build. */
trait DependencySources:
  def sourcesJars(using Frame): Chunk[SourcesJar] < (Async & Abort[BuildFailure])

/** What inspect asks a workspace's build. */
trait Classpaths:
  def classpaths(using Frame): Chunk[ModuleClasspath] < (Async & Abort[BuildFailure])

/** What the compile tool asks a workspace's build; names and files resolve to modules it lists itself. */
trait Compilation extends ModuleListing:

  /** The module holding `file`, a real path, among those of `platform` when given. A file shared across platforms
    * belongs to its JVM module.
    */
  def moduleOf(file: Path, platform: Maybe[Platform])(using Frame): Maybe[Module] < (Async & Abort[BuildFailure])

  /** Compiles `modules`, with the diagnostics to show; `onProgress` gets sbt's progress messages. */
  def compile(modules: Chunk[ModuleId], onProgress: String => Unit < Sync)(using
      Frame
  ): (Compiled, Chunk[FileDiagnostics]) < (Async & Abort[BuildFailure])

/** What the test tool asks a workspace's build; the tool compiles before it tests. */
trait Testing extends Compilation:

  /** Runs sbt's `testOnly` with each item's classes; `onLog` gets every line sbt logs. */
  def test(tests: Chunk[ModuleTests], onLog: LogLine => Unit < Sync)(using
      Frame
  ): Tested < (Async & Abort[BuildFailure])

  /** Each module's `target` folder. */
  def outputPaths(modules: Chunk[ModuleId])(using Frame): Chunk[Path] < (Async & Abort[BuildFailure])

/** What the run-command tool asks a workspace's build. */
trait CommandRunning:

  /** Runs `commandLine` as typed at sbt's prompt, with the diagnostics to show; `onProgress` gets sbt's progress
    * messages.
    */
  def runCommand(commandLine: String, onProgress: String => Unit < Sync)(using
      Frame
  ): (Ran, Chunk[FileDiagnostics]) < (Async & Abort[BuildFailure])

/** What the format tool asks a workspace's build, which formats with sbt-scalafmt. */
trait Formatting:

  /** Formats `files`, at least one, real paths in this workspace, in one run; `onProgress` gets sbt's progress
    * messages.
    */
  def format(files: Chunk[Path], onProgress: String => Unit < Sync)(using
      Frame
  ): Formatted < (Async & Abort[BuildFailure])

  /** Formats every module's sources and the build's `*.sbt` and `project/` files. */
  def formatAll(onProgress: String => Unit < Sync)(using Frame): Formatted < (Async & Abort[BuildFailure])

/** What import-build asks a workspace's build. */
trait Reloading:

  /** Reloads the build definition; starts sbt instead when none is running. */
  def reload(using Frame): Unit < (Async & Abort[BuildFailure])
