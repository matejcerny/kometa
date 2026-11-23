package kometa.bsp

import kyo.*
import kyo.test.*

class NullResultTest extends Test[Any]:
  private val repaired = JsonRpcResponse(
    JsonRpcId(1),
    Present(Structure.Value.Record(Chunk.empty)),
    error = Absent,
    extras = Absent
  )

  "a null result becomes a success with {}" in {
    val malformed = JsonRpcMalformedMessage(
      Present(JsonRpcId(1)),
      reason = "null result",
      raw = FakeBspServer.json("""{"jsonrpc":"2.0","id":1,"result":null}""")
    )
    assert(NullResult.repair(malformed) == repaired)
  }

  "a null result with a null error is still repaired" in {
    val malformed = JsonRpcMalformedMessage(
      Present(JsonRpcId(1)),
      reason = "null result",
      raw = FakeBspServer.json("""{"jsonrpc":"2.0","id":1,"result":null,"error":null}""")
    )
    assert(NullResult.repair(malformed) == repaired)
  }

  "a malformed message without an id is left alone" in {
    val malformed = JsonRpcMalformedMessage(
      id = Absent,
      reason = "no id",
      raw = FakeBspServer.json("""{"jsonrpc":"2.0","result":null}""")
    )
    assert(NullResult.repair(malformed) == malformed)
  }

  "other envelopes pass through unchanged" in {
    val envelopes = Chunk(
      repaired,
      JsonRpcNotification("build/taskStart", Present(FakeBspServer.json("""{"result":null}""")), extras = Absent),
      JsonRpcMalformedMessage(
        Present(JsonRpcId(1)),
        reason = "no result",
        raw = FakeBspServer.json("""{"jsonrpc":"2.0","id":1}""")
      )
    )
    envelopes.foreach(envelope => assert(NullResult.repair(envelope) == envelope, envelope.toString))
  }

  "a null result with a real error is left alone" in {
    val malformed = JsonRpcMalformedMessage(
      Present(JsonRpcId(1)),
      reason = "both result and error",
      raw = FakeBspServer.json("""{"jsonrpc":"2.0","id":1,"result":null,"error":{"code":-32603,"message":"boom"}}""")
    )
    assert(NullResult.repair(malformed) == malformed)
  }
end NullResultTest
