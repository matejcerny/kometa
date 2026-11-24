package kometa.server

import kyo.*

/** Tells when the transport closes, or input ends and every request read is answered or cancelled. */
final private[server] class DrainingTransport private (
    underlying: JsonRpcTransport,
    unanswered: AtomicRef[Set[JsonRpcId]],
    inputEnded: Promise[Unit, Any],
    closed: Promise[Unit, Any]
) extends JsonRpcTransport:

  def send(envelope: JsonRpcEnvelope)(using Frame): Unit < (Async & Abort[Closed | JsonRpcError]) =
    envelope match
      case response: JsonRpcResponse => Sync.ensure(answered(response.id))(underlying.send(envelope))
      case _                         => underlying.send(envelope)

  def incoming(using Frame): Stream[JsonRpcEnvelope, Async & Abort[Closed]] =
    Stream(Sync.ensure(inputEnded.completeUnitDiscard)(underlying.incoming.tap(track).emit))

  // Kyo closes early on protocol errors and drops queued replies.
  def close(using Frame): Unit < Async = closed.completeUnitDiscard.andThen(underlying.close)

  def awaitEnd(using Frame): Unit < Async = Async.race(closed.get, inputEnded.get.andThen(allAnswered))

  private def track(envelope: JsonRpcEnvelope)(using Frame): Unit < Sync =
    envelope match
      case request: JsonRpcRequest => unanswered.updateAndGet(_ + request.id).unit
      // A cancelled request gets no reply.
      case JsonRpcNotification("notifications/cancelled", Present(params), _) =>
        Structure.decode[DrainingTransport.Cancelled](params) match
          case Result.Success(cancelled) => answered(cancelled.requestId)
          case _                         => Kyo.unit
      case _ => Kyo.unit

  private def answered(id: JsonRpcId)(using Frame): Unit < Sync = unanswered.updateAndGet(_ - id).unit

  private def allAnswered(using Frame): Unit < Async =
    unanswered.get.map: requests =>
      if requests.isEmpty then Kyo.unit else Async.sleep(10.millis).andThen(allAnswered)
end DrainingTransport

private[server] object DrainingTransport:
  final private case class Cancelled(requestId: JsonRpcId) derives Schema

  def init(underlying: JsonRpcTransport)(using Frame): DrainingTransport < Sync =
    for
      unanswered <- AtomicRef.init(Set.empty[JsonRpcId])
      inputEnded <- Promise.init[Unit, Any]
      closed <- Promise.init[Unit, Any]
    yield DrainingTransport(underlying, unanswered, inputEnded, closed)
