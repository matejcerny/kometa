package kometa.sbt.domain

import kyo.*

opaque type BuildTargetId = String

object BuildTargetId:
  def apply(uri: String): BuildTargetId = uri

  given CanEqual[BuildTargetId, BuildTargetId] = CanEqual.derived

  given Schema[BuildTargetId] = BuildTargetIdSchema.schema

  extension (id: BuildTargetId) def uri: String = id

// Outside the opaque scope, where Tag can tell BuildTargetId from String.
private object BuildTargetIdSchema:
  private final case class Wire(uri: String) derives Schema

  // The wire shape stays `{ "uri": ... }`.
  val schema: Schema[BuildTargetId] =
    Schema[Wire].transform[BuildTargetId](wire => BuildTargetId(wire.uri))(id => Wire(id.uri))
