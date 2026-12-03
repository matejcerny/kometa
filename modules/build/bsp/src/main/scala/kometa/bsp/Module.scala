package kometa.bsp

import kyo.*

final case class BuildTargetId(uri: String) derives Schema, CanEqual

enum Platform derives CanEqual:
  case Jvm, Js, Native

/** A build target as Kometa shows it. `isSbtBuild` marks the build definition (`project/`), `isTest` a `Test`
  * configuration.
  */
final case class Module(
    id: BuildTargetId,
    name: String,
    platform: Platform,
    scalaVersion: String,
    isSbtBuild: Boolean,
    isTest: Boolean
):
  /** The name without its project's platform suffix: `kyo-core-test` for `kyo-coreJS-test`, `core2_13` for
    * `coreJS2_13`.
    */
  def baseName: String =
    Module.project(id) match
      // Config ids aren't display names: `IntegrationTest` shows as `it`.
      case Present(project @ Module.suffixed(base, _, scalaVersion)) if name.startsWith(project) =>
        base + scalaVersion + name.drop(project.length)
      case _ => name
end Module

object Module:
  /** An sbt project id ending in a platform suffix, then an optional Scala version, as in `coreJS2_13`. */
  private val suffixed = """(.*?)(JVM|JS|Native)((?:\d+(?:_\d+)*)?)""".r

  /** A target id, `<build uri>#<project>/<config>`. */
  private val targetId = """.*#([^/]*)/[^/]*""".r

  /** The platform `name`'s suffix names: JS for `coreJS2_13`, Absent for `core` and `jsonJSONs`. */
  def platformSuffix(name: String): Maybe[Platform] =
    name match
      case suffixed(_, "JVM", _)    => Present(Platform.Jvm)
      case suffixed(_, "JS", _)     => Present(Platform.Js)
      case suffixed(_, "Native", _) => Present(Platform.Native)
      case _                        => Absent

  /** The sbt project of a target id, `coreJS` for `file:/work/#coreJS/Test`. */
  def project(id: BuildTargetId): Maybe[String] =
    id.uri match
      case targetId(project) => Present(project)
      case _                 => Absent
end Module

final case class UnsupportedBuildTarget(id: BuildTargetId, reason: String)
