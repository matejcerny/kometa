package kometa.sbt

import kometa.domain.{ FileUri, ModuleName, Platform }
import kometa.sbt.domain.{
  BuildTarget,
  SbtBuildTarget,
  ScalaBuildTarget,
  Target,
  UnsupportedBuildTarget,
  WorkspaceBuildTargetsResult
}
import kyo.*

/** sbt's answer to the `bspWorkspaceBuildTargets` command. */
final class BuildTargets private (private val result: WorkspaceBuildTargetsResult):

  def modules(using Frame): Chunk[Target] < Abort[UnsupportedBuildTarget] =
    Kyo.foreach(result.targets)(BuildTargets.toModule)

  def baseFolders: Chunk[Path] = result.targets.flatMap(_.baseDirectory.flatMap(FileUri.toPath).toChunk)

  /** The sbt project based in its build's folder, `root` for `file:/work/#root/Compile` based in `/work`. */
  def rootProject: Maybe[String] =
    Maybe.fromOption(result.targets.find(BuildTargets.isRoot)).flatMap(target => Target.project(target.id))

object BuildTargets:
  given Schema[BuildTargets] = summon[Schema[WorkspaceBuildTargetsResult]].transform(BuildTargets(_))(_.result)

  private def isRoot(target: BuildTarget): Boolean =
    val build = FileUri.toPath(FileUri(target.id.uri.takeWhile(_ != '#')))
    target.baseDirectory.flatMap(FileUri.toPath).exists(base => build.exists(_ == base))

  private def toModule(target: BuildTarget)(using Frame): Target < Abort[UnsupportedBuildTarget] =
    def unsupported(reason: String): UnsupportedBuildTarget = UnsupportedBuildTarget(target.id, reason)
    def decode[A: Schema](data: Structure.Value): A < Abort[UnsupportedBuildTarget] =
      Abort.get(Structure.decode[A](data).mapFailure(error => unsupported(error.getMessage)))
    def module(scala: ScalaBuildTarget, isSbtBuild: Boolean): Target < Abort[UnsupportedBuildTarget] =
      platform(scala.platform).map: platform =>
        val name = ModuleName(target.displayName.getOrElse(target.id.uri))
        Target(target.id, name, platform, scala.scalaVersion, isSbtBuild, isTest = target.tags.contains("test"))
    def platform(code: Int): Platform < Abort[UnsupportedBuildTarget] = code match
      // sbt reports every target as JVM.
      case 1 => Target.project(target.id).flatMap(Platform.fromSuffix).getOrElse(Platform.Jvm)
      case 2 => Platform.Js
      case 3 => Platform.Native
      case _ => Abort.fail(unsupported(s"unknown platform $code"))

    (target.dataKind, target.data) match
      case (Present("scala"), Present(data)) =>
        decode[ScalaBuildTarget](data).map(scala => module(scala, isSbtBuild = false))
      case (Present("sbt"), Present(data)) =>
        decode[SbtBuildTarget](data).map(sbt => module(sbt.scalaBuildTarget, isSbtBuild = true))
      case (dataKind, _) => Abort.fail(unsupported(s"no Scala data, dataKind $dataKind"))
  end toModule
end BuildTargets
