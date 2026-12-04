package kometa.bsp

import kometa.Named
import kometa.Platform
import kyo.*

final case class BuildTargetId(uri: String) derives Schema, CanEqual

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
) extends Named:
  /** The name without its project's platform suffix: `kyo-core-test` for `kyo-coreJS-test`, `core2_13` for
    * `coreJS2_13`.
    */
  def baseName: String =
    Module.project(id) match
      // Config ids aren't display names: `IntegrationTest` shows as `it`.
      case Present(project) if name.startsWith(project) =>
        Platform.unsuffixed(project).fold(name)(_ + name.drop(project.length))
      case _ => name
end Module

object Module:
  /** A target id, `<build uri>#<project>/<config>`. */
  private val targetId = """.*#([^/]*)/[^/]*""".r

  /** The sbt project of a target id, `coreJS` for `file:/work/#coreJS/Test`. */
  def project(id: BuildTargetId): Maybe[String] =
    id.uri match
      case targetId(project) => Present(project)
      case _                 => Absent

final case class UnsupportedBuildTarget(id: BuildTargetId, reason: String):
  def message: String = s"Unsupported build target ${id.uri}: $reason"
