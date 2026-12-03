package kometa.bsp

import kyo.*

/** The sbt side of a BSP connection, answering requests with canned JSON. */
final class FakeBspServer(log: AtomicRef[Chunk[FakeBspServer.Received]], transport: JsonRpcTransport):
  def received(using Frame): Chunk[FakeBspServer.Received] < Sync = log.get

  /** Ends the connection, as sbt dying does. */
  def close(using Frame): Unit < Async = transport.close

  /** Waits until `method` arrives: inbound notifications are handled on a separate fiber. */
  def awaitReceived(method: String)(using Frame): Unit < Async =
    log.get.map: entries =>
      if entries.exists(_.method == method) then () else Async.sleep(1.millis).andThen(awaitReceived(method))

object FakeBspServer:
  final case class Received(method: String, params: Structure.Value)

  private val requests =
    Chunk(
      "build/initialize",
      "workspace/buildTargets",
      "buildTarget/sources",
      "buildTarget/outputPaths",
      "buildTarget/compile",
      "buildTarget/test",
      "workspace/reload",
      "build/shutdown"
    )
  private val notifications = Chunk("build/initialized", "build/exit")

  private val defaultReplies = Map(
    "build/initialize" -> """{"displayName":"sbt","version":"2.1.0","bspVersion":"2.1.0","capabilities":{}}""",
    "buildTarget/outputPaths" -> """{"items":[]}""",
    "buildTarget/compile" -> """{"statusCode":1}""",
    "buildTarget/test" -> """{"statusCode":1}"""
  )

  /** `replies` maps a request method to its JSON result, overriding the defaults. `errors` maps a request method to the
    * error it answers with instead. `beforeCompileReply` gets the `originId`s of all compiles so far, the current one
    * last, and returns the notifications (method, JSON params) to push before the compile reply. `beforeTestReply` and
    * `beforeReloadReply` are the notifications to push before each test or reload reply. `holdReply` runs before each
    * reply, given the request method.
    */
  def init(
      transport: JsonRpcTransport,
      replies: Map[String, String] = Map.empty,
      errors: Map[String, JsonRpcError] = Map.empty,
      beforeCompileReply: Chunk[String] => Chunk[(String, String)] = _ => Chunk.empty,
      beforeTestReply: Chunk[(String, String)] = Chunk.empty,
      beforeReloadReply: Chunk[(String, String)] = Chunk.empty,
      holdReply: String => Unit < Async = _ => ()
  )(using Frame): FakeBspServer < (Async & Scope) =
    for
      log <- AtomicRef.init(Chunk.empty[Received])
      handlerPromise <- Promise.init[JsonRpcHandler, Any]
      record = (method: String, params: Structure.Value) => log.updateAndGet(_.append(Received(method, params)))
      allReplies = defaultReplies ++ replies
      reply = (method: String) =>
        errors.get(method) match
          case Some(error) => Abort.fail(error)
          case None        => json(allReplies.getOrElse(method, "null")): Structure.Value < Abort[JsonRpcError]
      push = (pushed: Chunk[(String, String)]) =>
        handlerPromise.get.map: handler =>
          Kyo.foreachDiscard(pushed):
            case (notification, json) =>
              Abort.run[Closed](handler.notify(notification, FakeBspServer.json(json))).unit
      beforeReply = (method: String, entries: Chunk[Received]) =>
        method match
          case "buildTarget/compile" =>
            push(beforeCompileReply(entries.filter(_.method == method).map(entry => originId(entry.params))))
          case "buildTarget/test" => push(beforeTestReply)
          case "workspace/reload" => push(beforeReloadReply)
          case _                  => (): Unit < Async
      requestRoutes = requests.map: method =>
        JsonRpcRoute.request[Structure.Value, Structure.Value](method): (params, _) =>
          record(method, params)
            .map(entries => beforeReply(method, entries))
            .andThen(holdReply(method))
            .andThen(reply(method))
      notificationRoutes = notifications.map: method =>
        JsonRpcRoute.notification[Structure.Value](method)((params, _) => record(method, params).unit)
      handler <- JsonRpcHandler.init(transport, requestRoutes ++ notificationRoutes)
      _ <- handlerPromise.complete(Result.succeed(handler))
    yield FakeBspServer(log, transport)

  /** A client connected to a fake server, with the handshake done. */
  def connect(
      replies: Map[String, String] = Map.empty,
      errors: Map[String, JsonRpcError] = Map.empty,
      beforeCompileReply: Chunk[String] => Chunk[(String, String)] = _ => Chunk.empty,
      beforeTestReply: Chunk[(String, String)] = Chunk.empty
  )(using Frame): (BspClient, FakeBspServer) < (Async & Scope & Abort[JsonRpcError | Closed]) =
    for
      (clientSide, serverSide) <- WirePair.init
      server <- init(serverSide, replies, errors, beforeCompileReply, beforeTestReply)
      client <- BspClient.init(clientSide, workspace = Path("/work"))
    yield (client, server)

  /** A `build/publishDiagnostics` notification for `file` in the `core` module, one error per message; no `originId`,
    * as sbt.
    */
  def publishDiagnostics(file: String, reset: Boolean, messages: String*): (String, String) =
    val diagnostics = messages
      .map(message => s"""{"range":{"start":{"line":1,"character":2},"end":{"line":1,"character":5}},"severity":1,
           |"source":"sbt","code":"7","message":"$message","relatedInformation":[],
           |"dataKind":"scala","data":{"actions":[]}}""".stripMargin)
      .mkString("[", ",", "]")
    "build/publishDiagnostics" ->
      s"""{"textDocument":{"uri":"file:/work/core/src/main/scala/$file"},
         |"buildTarget":{"uri":"file:/work/#core/Compile"},"reset":$reset,
         |"diagnostics":$diagnostics}""".stripMargin

  /** sbt reports failures as internal errors; a custom error keeps the message unprefixed. */
  def sbtError(message: String)(using Frame): JsonRpcError = JsonRpcCustomError(-32603, message)

  def json(text: String)(using Frame): Structure.Value =
    Json.decode[Structure.Value](text).getOrThrow

  private def originId(params: Structure.Value): String =
    params match
      case Structure.Value.Record(fields) =>
        fields.collectFirst { case ("originId", Structure.Value.Str(id)) => id }.getOrElse("")
      case _ => ""
end FakeBspServer
