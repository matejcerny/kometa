package kometa.bsp

import kyo.*

/** sbt could not be reached, or its build failed to load. */
final case class ConnectionFailed(message: String) derives CanEqual

/** The BSP connection's state: calls wait while it connects and fail at once after it failed. */
final class BspConnection private (
    connector: JsonRpcTransport < (Async & Scope & Abort[ConnectionFailed]),
    workspace: Path,
    // Pending while connecting or reloading, then the client or the error.
    state: AtomicRef[Promise[BspClient, Abort[ConnectionFailed]]],
    // Owns the open connection's scope; interrupting it closes the connection.
    connection: AtomicRef[Fiber[Unit, Any]]
):

  // A waiter's interrupt would otherwise complete the shared promise.
  def client(using Frame): BspClient < (Async & Abort[ConnectionFailed]) =
    state.get.map(_.uninterruptible.map(_.get))

  /** Reloads a ready build, or reconnects after a failure. A call during a connect or import joins it. */
  def importBuild(using Frame): Unit < (Async & Abort[ConnectionFailed]) =
    for
      current <- state.get
      settled <- current.done
      // Runs on its own fiber, so cancelling the caller can't leave the state pending.
      _ <- if settled then Async.uninterruptible(claim(current)) else Kyo.unit
      _ <- client
    yield ()

  private def claim(settled: Promise[BspClient, Abort[ConnectionFailed]])(using Frame): Unit < Async =
    for
      outcome <- Abort.run[ConnectionFailed](settled.get)
      next <- Promise.init[BspClient, Abort[ConnectionFailed]]
      claimed <- state.compareAndSet(settled, next)
      _ <- if claimed then start(outcome, next) else Kyo.unit
    yield ()

  private def start(outcome: Result[ConnectionFailed, BspClient], next: Promise[BspClient, Abort[ConnectionFailed]])(
      using Frame
  ): Unit < Async =
    outcome match
      case Result.Success(client) =>
        Abort.run[JsonRpcError | Closed](client.reload).map(result => settle(next, result.map(_ => client)))
      case _ => reconnect(next)

  private def reconnect(next: Promise[BspClient, Abort[ConnectionFailed]])(using Frame): Unit < Async =
    for
      previous <- connection.get
      _ <- previous.interrupt
      opened <- Fiber.initUnscoped(Scope.run(open(next)))
      _ <- connection.set(opened)
    yield ()

  /** Keeps the connection open until its fiber is interrupted. */
  private def open(next: Promise[BspClient, Abort[ConnectionFailed]])(using Frame): Unit < (Async & Scope) =
    Abort
      .run[JsonRpcError | Closed | ConnectionFailed](
        connector.map(transport => BspClient.init(transport, workspace))
      )
      .map {
        case Result.Success(client) => settle(next, Result.succeed(client)).andThen(Async.never[Unit])
        case failure                => settle(next, failure)
      }

  private def settle(next: Promise[BspClient, Abort[ConnectionFailed]], result: Result[Any, BspClient])(using
      Frame
  ): Unit < Sync =
    next.completeDiscard(result.mapError(BspConnection.failed).map(client => client: BspClient < Any))

  private def close(using Frame): Unit < Sync =
    connection.get.map(_.interrupt).unit
end BspConnection

object BspConnection:

  /** Starts connecting in the background. `connector` runs again on each reconnect. */
  def init(connector: JsonRpcTransport < (Async & Scope & Abort[ConnectionFailed]), workspace: Path)(using
      Frame
  ): BspConnection < (Async & Scope) =
    for
      first <- Promise.init[BspClient, Abort[ConnectionFailed]]
      state <- AtomicRef.init(first)
      connection <- AtomicRef.init(Fiber.unit)
      bsp = BspConnection(connector, workspace, state, connection)
      _ <- Scope.ensure(bsp.close)
      _ <- bsp.reconnect(first)
    yield bsp

  // kyo RC7 prefixes a received -32603 message once per decode; sbt sends load failures as -32603.
  private val internalErrorPrefix = "^(Internal error during internal operation: )+".r

  private def failed(error: Result.Error[Any]): ConnectionFailed =
    error.failureOrPanic match
      case failed: ConnectionFailed    => failed
      case error: JsonRpcInternalError => ConnectionFailed(internalErrorPrefix.replaceFirstIn(error.message, ""))
      case error: JsonRpcError         => ConnectionFailed(error.message)
      case error: Throwable            => ConnectionFailed(error.getMessage)
      case error                       => ConnectionFailed(error.toString)
end BspConnection
