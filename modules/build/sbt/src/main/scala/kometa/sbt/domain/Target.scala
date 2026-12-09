package kometa.sbt.domain

import kometa.domain.{ ModuleName, Named, Platform, ScalaVersion }
import kyo.*

/** A build target as Kometa shows it. `isSbtBuild` marks the build definition (`project/`), `isTest` a `Test`
  * configuration.
  */
final case class Target(
    id: BuildTargetId,
    name: ModuleName,
    platform: Platform,
    scalaVersion: ScalaVersion,
    isSbtBuild: Boolean,
    isTest: Boolean
) extends Named:
  /** The name without its project's platform suffix: `kyo-core-test` for `kyo-coreJS-test`, `core2_13` for
    * `coreJS2_13`.
    */
  def baseName: String =
    Target.project(id) match
      // Config ids aren't display names: `IntegrationTest` shows as `it`.
      case Present(project) if name.value.startsWith(project) =>
        Platform.unsuffixed(project).fold(name.value)(_ + name.value.drop(project.length))
      case _ => name.value
end Target

object Target:
  /** A target id, `<build uri>#<project>/<config>`. */
  private val targetId = """.*#([^/]*)/[^/]*""".r

  /** The sbt project of a target id, `coreJS` for `file:/work/#coreJS/Test`. */
  def project(id: BuildTargetId): Maybe[String] =
    id.uri match
      case targetId(project) => Present(project)
      case _                 => Absent
