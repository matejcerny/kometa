package kometa.sbt.domain

final case class UnsupportedBuildTarget(id: BuildTargetId, reason: String):
  def message: String = s"Unsupported build target ${id.uri}: $reason"
