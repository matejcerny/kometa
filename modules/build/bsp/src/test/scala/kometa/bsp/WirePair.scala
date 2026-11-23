package kometa.bsp

import kyo.*

/** Two `Content-Length`-framed transports joined by byte pipes, as Kometa and sbt are over stdio. */
object WirePair:
  def init(using Frame): (JsonRpcTransport, JsonRpcTransport) < (Async & Scope) =
    for
      aToB <- Channel.initUnscoped[Chunk[Byte]](64)
      bToA <- Channel.initUnscoped[Chunk[Byte]](64)
      a <- JsonRpcTransport.fromWire(pipe(out = aToB, in = bToA), JsonRpcFramer.contentLength)
      b <- JsonRpcTransport.fromWire(pipe(out = bToA, in = aToB), JsonRpcFramer.contentLength)
    yield (a, b)

  private def pipe(out: Channel[Chunk[Byte]], in: Channel[Chunk[Byte]]): JsonRpcWireTransport =
    new JsonRpcWireTransport:
      def send(bytes: Chunk[Byte])(using Frame): Unit < (Async & Abort[Closed]) = out.put(bytes)
      def incoming(using Frame): Stream[Chunk[Byte], Async & Abort[Closed]] = in.streamUntilClosed()
      def close(using Frame): Unit < Async = out.close.andThen(in.close).unit
