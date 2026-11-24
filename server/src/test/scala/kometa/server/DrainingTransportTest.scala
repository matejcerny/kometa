package kometa.server

import kyo.*
import kyo.test.*

class DrainingTransportTest extends Test[Any]:
  private val request = JsonRpcRequest(JsonRpcId(1L), "tools/call", params = Absent, extras = Absent)

  private def reading(envelopes: JsonRpcEnvelope*): JsonRpcTransport =
    new JsonRpcTransport:
      def send(envelope: JsonRpcEnvelope)(using Frame): Unit < (Async & Abort[Closed | JsonRpcError]) = Kyo.unit
      def incoming(using Frame): Stream[JsonRpcEnvelope, Async & Abort[Closed]] = Stream.init(Chunk.from(envelopes))
      def close(using Frame): Unit < Async = Kyo.unit

  "the end waits for the reply to every request read" in:
    for
      transport <- DrainingTransport.init(reading(request))
      _ <- transport.incoming.discard
      beforeReply <- Abort.run[Timeout](Async.timeout(100.millis)(transport.awaitEnd))
      _ <- transport.send(JsonRpcResponse.success(request.id, Structure.Value.Record(Chunk.empty)))
      afterReply <- Abort.run[Timeout](Async.timeout(5.seconds)(transport.awaitEnd))
    yield assert(beforeReply.isFailure && afterReply.isSuccess, s"$beforeReply $afterReply")

  "closing ends the wait for unanswered requests and for input" in:
    val endless = new JsonRpcTransport:
      def send(envelope: JsonRpcEnvelope)(using Frame): Unit < (Async & Abort[Closed | JsonRpcError]) = Kyo.unit
      def incoming(using Frame): Stream[JsonRpcEnvelope, Async & Abort[Closed]] =
        Stream(Emit.value(Chunk(request)).andThen(Async.never))
      def close(using Frame): Unit < Async = Kyo.unit
    for
      transport <- DrainingTransport.init(endless)
      _ <- Fiber.init(transport.incoming.discard)
      _ <- transport.close
      end <- Abort.run[Timeout](Async.timeout(5.seconds)(transport.awaitEnd))
    yield assert(end.isSuccess, end.toString)

  "a cancelled request needs no reply" in:
    val cancelled = Structure.Value.Record(
      Chunk("requestId" -> Structure.Value.Integer(1), "reason" -> Structure.Value.Str("user"))
    )
    val cancel = JsonRpcNotification("notifications/cancelled", Present(cancelled), extras = Absent)
    for
      transport <- DrainingTransport.init(reading(request, cancel))
      _ <- transport.incoming.discard
      end <- Abort.run[Timeout](Async.timeout(5.seconds)(transport.awaitEnd))
    yield assert(end.isSuccess, end.toString)
end DrainingTransportTest
