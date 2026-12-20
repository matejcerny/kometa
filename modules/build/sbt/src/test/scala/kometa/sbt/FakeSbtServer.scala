package kometa.sbt

import kometa.domain.BuildFailure
import kometa.sbt.domain.{ Address, CancelRequestParams, ExecParams, Initialize }
import kyo.*
import kyo.net.{ Connection, NetPlatform }

/** An sbt server on a Unix socket or TCP, serving every connection until the scope closes. */
object FakeSbtServer:
  /** Accepts or refuses an initialize's token. */
  private type Check = Maybe[String] => Unit < (Async & Abort[JsonRpcError | FileSystemException])

  /** What it does for a command line: run `arrived`, push `notifications` (method, JSON params), wait `hold`, run
    * `beforeReply`, then reply with JSON, or with an error's code and message. `after` follows the reply in the same
    * write, as sbt 1 sends the next command's. With `untilCancelled`, runs as sbt's task, replying only once a
    * `sbt/cancelRequest` cancels it, which runs `onCancel` before answering.
    */
  final case class Run(
      notifications: Chunk[(String, String)],
      reply: Either[(Int, String), String],
      hold: Duration = Duration.Zero,
      after: Chunk[(String, String)] = Chunk.empty,
      beforeReply: Unit < Async = Kyo.unit,
      arrived: Unit < Async = Kyo.unit,
      untilCancelled: Boolean = false,
      onCancel: Unit < Async = Kyo.unit
  )

  /** A reply without notifications. */
  def answer(json: String): Run = Run(Chunk.empty, Right(json))

  /** Serves `commands` in `workspace`, rejecting other command lines as sbt does. */
  def init(workspace: Path, commands: Map[String, Run])(using Frame): Unit < (Async & Scope & Abort[Any]) =
    val socket = workspace / "sock"
    serve(socket, commands).andThen(activeJson(workspace, socket))

  /** Serves `commands` in `workspace` over TCP, checking tokens as sbt does: each accepted one is replaced. With
    * `spent`, another client spends the first token before it is checked.
    */
  def initTcp(workspace: Path, commands: Map[String, Run], spent: Boolean = false)(using
      Frame
  ): Unit < (Async & Scope & Abort[Any]) =
    val tokenFile = workspace / "token.json"
    for
      issued <- AtomicInt.init
      unspent <- AtomicBoolean.init(spent)
      issue = issued.incrementAndGet.map(count => Path.run(tokenFile.write(s"""{"token":"token-$count"}""")))
      check: Check = token =>
        for
          spentByOther <- unspent.compareAndSet(true, false)
          _ <- if spentByOther then issue else Kyo.unit
          current <- issued.get
          _ <-
            if token.exists(_ == s"token-$current") then issue
            else Abort.fail(JsonRpcCustomError(-32600, "invalid token"))
        yield ()
      _ <- issue
      port <- listen(Address.Tcp("127.0.0.1", port = 0), commands, check)
      _ <- writeActiveJson(workspace, s"""{"uri":"tcp://127.0.0.1:$port","tokenfilePath":"$tokenFile"}""")
    yield ()
    end for
  end initTcp

  /** Returns once the socket listens. */
  def serve(socket: Path, commands: Map[String, Run])(using Frame): Unit < (Async & Scope & Abort[Any]) =
    listen(Address.Unix(socket), commands, check = _ => Kyo.unit).unit

  /** Returns the port it listens on, or -1 on a Unix socket. */
  private def listen(address: Address, commands: Map[String, Run], check: Check)(using
      Frame
  ): Int < (Async & Scope & Abort[Any]) =
    AtomicRef
      .init(Maybe.empty[Running])
      .map: running =>
        Scope
          .acquireRelease(
            Sync.Unsafe.defer:
              val accept: Connection => Unit = connection =>
                Sync.Unsafe.evalOrThrow(Fiber.initUnscoped(session(connection, commands, check, running)).unit)
              val binding = address match
                case Address.Unix(socket)    => NetPlatform.transport.listenUnix(socket.toString, backlog = 16)(accept)
                case Address.Tcp(host, port) => NetPlatform.transport.listen(host, port, backlog = 16)(accept)
              binding.safe.get
          )(listener => Sync.Unsafe.defer(listener.close()))
          .map(_.port)

  /** sbt's running task: its request's connection and ID, and what cancels it. */
  private type Running = (Connection, JsonRpcId, Unit < Async)

  /** Points `workspace`'s `project/target/active.json` at `socket`. */
  def activeJson(workspace: Path, socket: Path)(using Frame): Unit < (Sync & Abort[BuildFailure]) =
    writeActiveJson(workspace, s"""{"uri":"local://$socket","serverId":"x"}""")

  private def writeActiveJson(workspace: Path, json: String)(using Frame): Unit < (Sync & Abort[BuildFailure]) =
    val target = workspace / "project" / "target"
    Abort.recover[FileSystemException](error => Abort.fail(BuildFailure(error.getMessage)))(
      Path.run(target.mkDir.andThen((target / "active.json").write(json)))
    )

  def json(text: String)(using Frame): Structure.Value = Json.decode[Structure.Value](text).getOrThrow

  /** Serves one connection until the client closes it. */
  private def session(
      connection: Connection,
      commands: Map[String, Run],
      check: Check,
      running: AtomicRef[Maybe[Running]]
  )(using Frame): Unit < Async =
    Abort
      .run[Any]:
        Scope.run:
          for
            closed <- Latch.init(1)
            trailing <- AtomicRef.init(Chunk.empty[JsonRpcEnvelope])
            transport <- JsonRpcTransport.fromWire(Wire(connection), JsonRpcFramer.contentLength)
            handler <- Promise.init[JsonRpcHandler, Any]
            server <- JsonRpcHandler.init(
              Ended(transport, closed, connection, trailing),
              JsonRpcRoute.request[Initialize, Structure.Value]("initialize")((params, _) =>
                check(params.initializationOptions.token).andThen(json("""{"capabilities":{}}"""))
              ),
              exec(handler, commands, trailing, connection, running),
              cancel(connection, running)
            )
            _ <- handler.complete(Result.succeed(server))
            _ <- closed.await
          yield ()
      .unit

  /** Leaves `trailing` the notifications to send with the reply, and `running` the request waiting for a cancellation.
    */
  private def exec(
      handler: Promise[JsonRpcHandler, Any],
      commands: Map[String, Run],
      trailing: AtomicRef[Chunk[JsonRpcEnvelope]],
      connection: Connection,
      running: AtomicRef[Maybe[Running]]
  )(using Frame): JsonRpcRoute[?, ?, ?] =
    JsonRpcRoute.request[ExecParams, Structure.Value]("sbt/exec"): (params, context) =>
      commands.get(params.commandLine) match
        case Some(run) =>
          for
            cancelled <- Latch.init(if run.untilCancelled then 1 else 0)
            // Registered before `arrived`, which may prompt the cancellation.
            _ <- context.requestId match
              case Present(id) if run.untilCancelled =>
                running.set(Present((connection, id, run.onCancel.andThen(cancelled.release))))
              case _ => Kyo.unit
            _ <- run.arrived
            server <- handler.get
            _ <- Kyo.foreachDiscard(run.notifications): (method, params) =>
              Abort.run[Closed](server.notify(method, json(params))).unit
            _ <- cancelled.await
            _ <- Async.sleep(run.hold)
            _ <- run.beforeReply
            _ <- trailing.set(
              run.after.map((method, params) => JsonRpcNotification(method, Present(json(params)), Absent))
            )
            reply <- run.reply match
              case Right(reply)          => Kyo.lift(json(reply))
              case Left((code, message)) => Abort.fail[JsonRpcError](JsonRpcCustomError(code, message))
          yield reply
        // sbt rejects an unknown command with an empty message.
        case None => Abort.fail(JsonRpcCustomError(-33000, ""))

  /** Cancels the `running` request it names from any connection, or with `__CancelAll` this connection's, as sbt does.
    */
  private def cancel(connection: Connection, running: AtomicRef[Maybe[Running]])(using
      Frame
  ): JsonRpcRoute[?, ?, ?] =
    JsonRpcRoute.request[CancelRequestParams, Structure.Value]("sbt/cancelRequest"): (params, _) =>
      running.get.map:
        case Present((owner, id, cancelTask))
            if id == JsonRpcId(params.id) || (params.id == "__CancelAll" && owner == connection) =>
          cancelTask.andThen(json("""{"status":"Task cancelled"}"""))
        case _ => Abort.fail(JsonRpcCustomError(-32800, "Task ID not matched"))

  /** Releases `closed` when the client closes the connection, and writes a reply together with `trailing`. */
  private final class Ended(
      transport: JsonRpcTransport,
      closed: Latch,
      connection: Connection,
      trailing: AtomicRef[Chunk[JsonRpcEnvelope]]
  ) extends JsonRpcTransport:
    def send(envelope: JsonRpcEnvelope)(using Frame): Unit < (Async & Abort[Closed | JsonRpcError]) =
      envelope match
        case _: JsonRpcResponse =>
          trailing
            .getAndSet(Chunk.empty)
            .map: after =>
              if after.isEmpty then transport.send(envelope) else writeTogether(envelope +: after)
        case _ => transport.send(envelope)

    /** One write, so the client reads `envelopes` at once. */
    private def writeTogether(envelopes: Chunk[JsonRpcEnvelope])(using Frame): Unit < (Async & Abort[Closed]) =
      Kyo
        .foreach(envelopes): envelope =>
          JsonRpcFramer.contentLength.frame(Chunk.from(Json.encode(Structure.encode(envelope)).getBytes("UTF-8")))
        .map(frames => connection.outbound.safe.put(Span.from(frames.flatten.toArray)))
    def incoming(using Frame): Stream[JsonRpcEnvelope, Async & Abort[Closed]] =
      transport.incoming.handle(Sync.ensure(closed.release)(_))
    def close(using Frame): Unit < Async = transport.close
  end Ended

  private final class Wire(connection: Connection) extends JsonRpcWireTransport:
    def send(bytes: Chunk[Byte])(using Frame): Unit < (Async & Abort[Closed]) =
      connection.outbound.safe.put(Span.from(bytes.toArray))
    def incoming(using Frame): Stream[Chunk[Byte], Async & Abort[Closed]] =
      connection.inbound.safe.streamUntilClosed().map(span => Chunk.from(span.toArray))
    def close(using Frame): Unit < Async = Sync.Unsafe.defer(connection.close())
end FakeSbtServer
