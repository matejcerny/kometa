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

/** A module as list-modules shows it. `isSbtBuild` marks the build definition (`project/`). */
final case class Module(id: ModuleId, name: String, baseName: String, platform: Platform, isSbtBuild: Boolean)
    extends Named derives CanEqual

/** The build couldn't answer; `message` is the tool error. */
final case class BuildFailure(message: String) derives CanEqual

/** A workspace's build, whichever way Kometa talks to sbt. */
trait Build:
  def modules(using Frame): Chunk[Module] < (Async & Abort[BuildFailure])

  /** Compiles `modules`, with the diagnostics to show; `onProgress` gets sbt's progress messages. */
  def compile(modules: Chunk[ModuleId], onProgress: String => Unit < Sync)(using
      Frame
  ): (Compiled, Chunk[FileDiagnostics]) < (Async & Abort[BuildFailure])
