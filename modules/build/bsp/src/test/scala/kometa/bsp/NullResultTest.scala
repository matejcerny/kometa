package kometa.bsp

import kyo.*
import kyo.test.*

class NullResultTest extends Test[Any]:
  "a null result with a real error is left alone" in {
    val malformed = JsonRpcMalformedMessage(
      Present(JsonRpcId(1)),
      reason = "both result and error",
      raw = FakeBspServer.json("""{"jsonrpc":"2.0","id":1,"result":null,"error":{"code":-32603,"message":"boom"}}""")
    )
    assert(NullResult.repair(malformed) == malformed)
  }
end NullResultTest
