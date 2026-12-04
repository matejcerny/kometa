package kometa.bsp

import kyo.*

/** kyo RC7 rejects `"result": null` as malformed; sbt answers `build/shutdown`, `workspace/reload` and `bspReload` with
  * it.
  */
object NullResult:
  private val nullResult = "result" -> Structure.Value.Null

  /** Replaces a `null` result with `{}`. */
  def repair(envelope: JsonRpcEnvelope)(using Frame): JsonRpcEnvelope =
    envelope match
      case JsonRpcMalformedMessage(Present(id), _, Structure.Value.Record(fields))
          if fields.contains(nullResult) && !fields
            .exists((key, value) => key == "error" && value != Structure.Value.Null) =>
        JsonRpcResponse(id, Present(Structure.Value.Record(Chunk.empty)), error = Absent, extras = Absent)
      case other => other
