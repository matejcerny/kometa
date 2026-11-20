package kometa.bsp

import kyo.*

final case class BuildTargetId(uri: String) derives Schema, CanEqual

enum Platform derives CanEqual:
  case Jvm, Js, Native

/** A build target as Kometa shows it. `isSbtBuild` marks the build definition (`project/`). */
final case class Module(id: BuildTargetId, name: String, platform: Platform, scalaVersion: String, isSbtBuild: Boolean)

final case class UnsupportedBuildTarget(id: BuildTargetId, reason: String)
