package kometa

import kyo.*

enum Platform derives CanEqual:
  case Jvm, Js, Native

object Platform:
  /** An sbt project id ending in a platform suffix, then an optional Scala version, as in `coreJS2_13`. */
  private val suffixed = """(.*?)(JVM|JS|Native)((?:\d+(?:_\d+)*)?)""".r

  /** The platform `name`'s suffix names: JS for `coreJS2_13`, Absent for `core` and `jsonJSONs`. */
  def fromSuffix(name: String): Maybe[Platform] =
    name match
      case suffixed(_, "JVM", _)    => Present(Platform.Jvm)
      case suffixed(_, "JS", _)     => Present(Platform.Js)
      case suffixed(_, "Native", _) => Present(Platform.Native)
      case _                        => Absent

  /** `project` without its platform suffix: `core2_13` for `coreJS2_13`, Absent for `core`. */
  def unsuffixed(project: String): Maybe[String] =
    project match
      case suffixed(base, _, scalaVersion) => Present(base + scalaVersion)
      case _                               => Absent
end Platform

/** Opaque to tools; each build maps it to its own targets. */
final case class ModuleId(value: String) derives CanEqual

/** What picking a module by name reads. `baseName` is the name without its project's platform suffix. */
trait Named:
  def name: String
  def baseName: String
  def platform: Platform

/** A module as list-modules shows it. `isSbtBuild` marks the build definition (`project/`), `isTest` a test
  * configuration.
  */
final case class Module(
    id: ModuleId,
    name: String,
    baseName: String,
    platform: Platform,
    isSbtBuild: Boolean,
    isTest: Boolean
) extends Named derives CanEqual

/** A source file, or a folder of them; `generated` marks those sbt generates. */
final case class SourceEntry(path: Path, isDirectory: Boolean, generated: Boolean) derives CanEqual:
  def contains(file: Path): Boolean =
    if isDirectory then file.parts.startsWith(path.parts) && file.parts.size > path.parts.size else file == path

/** A module's source entries, with its Scala version. */
final case class ScalaSources(scalaVersion: String, entries: Chunk[SourceEntry]) derives CanEqual

/** A dependency's sources jar; `version` is Absent when the jar's path doesn't name one. */
final case class SourcesJar(path: Path, artifact: String, version: Maybe[String]) derives CanEqual

/** The test classes to run in `module`, `*` for all. */
final case class ModuleTests(module: ModuleId, classes: Chunk[String]) derives CanEqual

/** The build couldn't answer; `message` is the tool error. */
final case class BuildFailure(message: String) derives CanEqual

/** What list-modules asks a workspace's build. */
trait ModuleListing:
  def modules(using Frame): Chunk[Module] < (Async & Abort[BuildFailure])

/** What find-symbol asks a workspace's build. */
trait DependencySources:
  def sourcesJars(using Frame): Chunk[SourcesJar] < (Async & Abort[BuildFailure])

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

/** What import-build asks a workspace's build. */
trait Reloading:

  /** Reloads the build definition; starts sbt instead when none is running. */
  def reload(using Frame): Unit < (Async & Abort[BuildFailure])
