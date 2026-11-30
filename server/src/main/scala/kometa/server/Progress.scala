package kometa.server

import kyo.*

/** A tool call's current status, sent as MCP progress every second while the call runs; `progress` counts the seconds.
  * Nothing is sent without the client's progress token.
  */
final class Progress private (status: AtomicRef[String]):

  /** Safe from any fiber: only the ticker, forked in the handler, sends. */
  def update(message: String)(using Frame): Unit < Sync = status.set(message)

object Progress:
  private val interval = 1.second

  /** Runs `use` inside an MCP tool handler, sending `status` until `use` updates it. */
  def run[A, S](status: String)(use: Progress => A < S)(using Frame): A < (S & Async) =
    AtomicRef
      .init(status)
      .map: current =>
        Fiber.use[Nothing, Unit, Any, Any](tick(current, seconds = 1))(_ => use(Progress(current)))

  private def tick(status: AtomicRef[String], seconds: Int)(using Frame): Unit < Async =
    for
      _ <- Async.sleep(interval)
      message <- status.get
      sent <- Abort.run[McpConnectionClosedException](Mcp.progress(seconds.toDouble, message = Present(message)))
      _ <- if sent.isSuccess then tick(status, seconds + 1) else Kyo.unit
    yield ()
end Progress
