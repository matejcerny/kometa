package kometa.bsp

import kyo.*

/** A connector that starts a new fake server on each connection attempt. */
final class FakeSbt private (
    attempts: AtomicInt,
    started: AtomicRef[Chunk[FakeBspServer]],
    closed: AtomicInt,
    failedAttempts: Set[Int],
    failedReloads: Set[Int],
    holdReply: String => Unit < Async
):
  /** Attempts are numbered from 1; those in `failedAttempts` fail with `FakeSbt.loadError`. Servers of attempts in
    * `failedReloads` answer `workspace/reload` with its message.
    */
  def connector(workspace: Path)(using
      Frame
  ): BspClient < (Async & Scope & Abort[JsonRpcError | Closed | ConnectionFailed]) =
    attempts.incrementAndGet.map: attempt =>
      if failedAttempts.contains(attempt) then Abort.fail(FakeSbt.loadError)
      else
        for
          (clientSide, serverSide) <- WirePair.init
          errors = if failedReloads.contains(attempt) then FakeSbt.reloadFails else Map.empty[String, JsonRpcError]
          server <- FakeBspServer.init(serverSide, errors = errors, holdReply = holdReply)
          _ <- started.updateAndGet(_.append(server))
          _ <- Scope.ensure(closed.incrementAndGet)
          client <- BspClient.init(clientSide, workspace)
        yield client

  def servers(using Frame): Chunk[FakeBspServer] < Sync = started.get

  /** Waits until `count` connections have closed: interrupted scopes close on another fiber. */
  def awaitClosed(count: Int)(using Frame): Unit < Async =
    closed.get.map(current => if current >= count then Kyo.unit else Async.sleep(1.millis).andThen(awaitClosed(count)))
end FakeSbt

object FakeSbt:
  val loadError: ConnectionFailed = ConnectionFailed("build.sbt:3: error: not found: value foo")
  private def reloadFails(using Frame): Map[String, JsonRpcError] =
    Map("workspace/reload" -> FakeBspServer.sbtError(loadError.message))

  def init(
      failedAttempts: Set[Int] = Set.empty,
      failedReloads: Set[Int] = Set.empty,
      holdReply: String => Unit < Async = _ => ()
  )(using Frame): FakeSbt < Sync =
    for
      attempts <- AtomicInt.init
      started <- AtomicRef.init(Chunk.empty[FakeBspServer])
      closed <- AtomicInt.init
    yield FakeSbt(attempts, started, closed, failedAttempts, failedReloads, holdReply)
end FakeSbt
