package kometa.bsp

import kometa.FileDiagnostics
import kometa.Severity
import kyo.*

/** sbt could not be reached, or its build failed to load. */
final case class ConnectionFailed(message: String) derives CanEqual

/** The BSP connection's state: the first call connects, calls wait while it connects and fail at once after it failed.
  * sbt closing the connection makes the next call connect again. Once the scope closes, calls fail at once.
  */
final class BspConnection private (
    connector: BspClient < (Async & Scope & Abort[JsonRpcError | Closed | ConnectionFailed]),
    onLoad: BspClient => Unit < Async,
    state: AtomicRef[BspConnection.State],
    connection: AtomicRef[BspConnection.Connection]
):
  import BspConnection.Connection
  import BspConnection.State

  def client(using Frame): BspClient < (Async & Abort[ConnectionFailed]) =
    started.map(awaitClient)

  /** Reloads a ready build, or reconnects and reloads after a failure; when not started it only connects. A call during
    * a connect or import joins it.
    */
  def importBuild(using Frame): Unit < (Async & Abort[ConnectionFailed]) =
    state.get.map(claimSettled).map(awaitClient).unit

  // A waiter's interrupt would otherwise complete the shared promise.
  private def awaitClient(outcome: Promise[BspClient, Abort[ConnectionFailed]])(using
      Frame
  ): BspClient < (Async & Abort[ConnectionFailed]) =
    outcome.uninterruptible.map(_.get)

  /** The current promise, connecting first when not started. */
  private def started(using Frame): Promise[BspClient, Abort[ConnectionFailed]] < Async =
    state.get.map:
      case State.Started(outcome) => outcome
      case State.NotStarted       =>
        Promise
          .init[BspClient, Abort[ConnectionFailed]]
          .map: first =>
            // Runs on its own fiber, so cancelling the caller can't leave the state pending.
            Async.uninterruptible(connect(first)).andThen(started)

  private def connect(first: Promise[BspClient, Abort[ConnectionFailed]])(using Frame): Unit < Async =
    state
      .compareAndSet(State.NotStarted, State.Started(first))
      .map(claimed => if claimed then reconnect(first, reload = false) else Kyo.unit)

  /** The promise an import waits on: its own reload's, so sbt closing the connection can't swap it for a reconnect. */
  private def claimSettled(current: State)(using Frame): Promise[BspClient, Abort[ConnectionFailed]] < Async =
    current match
      case State.NotStarted       => started
      case pending: State.Started =>
        pending.outcome.done.map: settled =>
          // Runs on its own fiber, so cancelling the caller can't leave the state pending.
          if settled then Async.uninterruptible(claim(pending)) else pending.outcome

  private def claim(settled: State.Started)(using Frame): Promise[BspClient, Abort[ConnectionFailed]] < Async =
    for
      outcome <- Abort.run[ConnectionFailed](settled.outcome.get)
      next <- Promise.init[BspClient, Abort[ConnectionFailed]]
      claimed <- state.compareAndSet(settled, State.Started(next))
      awaited <- if claimed then start(outcome, next).andThen(next) else started
    yield awaited

  private def start(outcome: Result[ConnectionFailed, BspClient], next: Promise[BspClient, Abort[ConnectionFailed]])(
      using Frame
  ): Unit < Async =
    outcome match
      case Result.Success(client) =>
        Abort.run[ConnectionFailed](BspConnection.reload(client).map(loaded)).map(settle(next, _))
      case _ => reconnect(next, reload = true)

  private def reconnect(next: Promise[BspClient, Abort[ConnectionFailed]], reload: Boolean)(using
      Frame
  ): Unit < Async =
    for
      opened <- Fiber.initUnscoped(Scope.run(open(next, reload)))
      // One swap: a concurrent close either gets `opened` or leaves it to this.
      previous <- connection.getAndUpdate:
        case Connection.Open(_) => Connection.Open(opened)
        case Connection.Closed  => Connection.Closed
      _ <- previous match
        case Connection.Open(fiber) => fiber.interrupt.unit
        case Connection.Closed      => opened.interrupt.andThen(settle(next, Result.fail(BspConnection.shutDown)))
    yield ()

  /** Keeps the connection open until sbt closes it or the fiber is interrupted. */
  private def open(next: Promise[BspClient, Abort[ConnectionFailed]], reload: Boolean)(using
      Frame
  ): Unit < (Async & Scope) =
    Abort
      .run[JsonRpcError | Closed | ConnectionFailed](
        connector
          // sbt keeps serving the last build that loaded, even after a failed reload.
          .map(client => if reload then BspConnection.reload(client) else client)
          .map(loaded)
      )
      .map:
        case Result.Success(client) =>
          settle(next, Result.succeed(client)).andThen(client.awaitClosed).andThen(forget)
        case failure => settle(next, failure)

  private def loaded(client: BspClient)(using Frame): BspClient < Async = onLoad(client).andThen(client)

  /** A reload still running on the closed connection fails by itself. */
  private def forget(using Frame): Unit < Sync =
    state.get.map:
      case State.NotStarted                 => Kyo.unit
      case started @ State.Started(outcome) =>
        outcome.done.map(settled => if settled then state.compareAndSet(started, State.NotStarted).unit else Kyo.unit)

  private def settle(
      next: Promise[BspClient, Abort[ConnectionFailed]],
      result: Result[JsonRpcError | Closed | ConnectionFailed, BspClient]
  )(using
      Frame
  ): Unit < Sync =
    next.completeDiscard(result.mapError(BspConnection.failed).map(client => client: BspClient < Any))

  private def close(using Frame): Unit < Sync =
    connection
      .getAndSet(Connection.Closed)
      .map:
        case Connection.Open(fiber) => fiber.interrupt.unit
        case Connection.Closed      => Kyo.unit
end BspConnection

object BspConnection:

  private enum State:
    case NotStarted
    // Pending while connecting or reloading, then the client or the error.
    case Started(outcome: Promise[BspClient, Abort[ConnectionFailed]])

  private enum Connection:
    // Owns the open connection's scope; interrupting it closes the connection.
    case Open(fiber: Fiber[Unit, Any])
    case Closed

  private[bsp] val shutDown: ConnectionFailed = ConnectionFailed("Kometa is shutting down.")

  /** Connects on the first call. `connector` opens a client and runs again on each reconnect. `onLoad` runs after each
    * connect or reload that succeeds, before waiting calls get the client.
    */
  def init(
      connector: BspClient < (Async & Scope & Abort[JsonRpcError | Closed | ConnectionFailed]),
      onLoad: BspClient => Unit < Async = _ => ()
  )(using Frame): BspConnection < (Sync & Scope) =
    for
      state <- AtomicRef.init[State](State.NotStarted)
      connection <- AtomicRef.init[Connection](Connection.Open(Fiber.unit))
      bsp = BspConnection(connector, onLoad, state, connection)
      _ <- Scope.ensure(bsp.close)
    yield bsp

  private def reload(client: BspClient)(using Frame): BspClient < (Async & Abort[ConnectionFailed]) =
    for
      before <- client.diagnostics
      reloaded <- Abort.run[JsonRpcError | Closed](client.reload)
      after <- client.diagnostics
      _ <- Abort.get(reloaded.mapError(error => reloadFailed(error, before, after)))
    yield client

  /** sbt's reply says only e.g. `Type error in expression`; the errors arrive as diagnostics. */
  private def reloadFailed(
      error: Result.Error[JsonRpcError | Closed],
      before: Chunk[FileDiagnostics],
      after: Chunk[FileDiagnostics]
  ): ConnectionFailed =
    val published = after
      .filterNot(before.contains)
      .flatMap: file =>
        val location = FileUri.toPath(file.fileUri).fold(file.fileUri)(_.toString)
        file.diagnostics
          .filter(_.severity == Severity.Error)
          .map: diagnostic =>
            s"$location:${diagnostic.start.line + 1}:${diagnostic.start.character + 1}: ${diagnostic.message}"
    ConnectionFailed((failed(error).message +: published).mkString("\n"))

  private def failed(error: Result.Error[JsonRpcError | Closed | ConnectionFailed]): ConnectionFailed =
    error.failureOrPanic match
      case failed: ConnectionFailed    => failed
      case error: JsonRpcInternalError => ConnectionFailed(BspClient.internalErrorMessage(error))
      case error: JsonRpcError         => ConnectionFailed(error.message)
      case error: Throwable            => ConnectionFailed(error.getMessage)
end BspConnection
