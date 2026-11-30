package kometa.bsp

import kometa.bsp.FakeBspServer.publishDiagnostics
import kyo.*
import kyo.test.*

class BspConnectionTest extends Test[Any]:
  private val workspace = Path("/work")

  "nothing connects before the first call" in:
    for
      sbt <- FakeSbt.init()
      connection <- BspConnection.init(sbt.connector(workspace))
      // Gives an eager connect time to start.
      _ <- Async.sleep(50.millis)
      before <- sbt.servers
      _ <- connection.client
      after <- sbt.servers
    yield
      assert(before.isEmpty, before.size.toString)
      assert(after.size == 1, after.size.toString)

  "sbt closing a ready connection makes the next call connect again, without a reload" in:
    for
      sbt <- FakeSbt.init()
      connection <- BspConnection.init(sbt.connector(workspace))
      _ <- connection.client
      first <- firstServer(sbt)
      _ <- first.close
      _ <- sbt.awaitClosed(1)
      _ <- connection.client
      servers <- sbt.servers
      received <- servers.last.received
    yield
      assert(servers.size == 2, servers.size.toString)
      assert(!received.exists(_.method == "workspace/reload"), received.toString)

  "sbt closing the connection after a reload makes the next call connect again" in:
    for
      sbt <- FakeSbt.init()
      connection <- BspConnection.init(sbt.connector(workspace))
      _ <- connection.importBuild
      _ <- connection.importBuild
      first <- firstServer(sbt)
      _ <- first.close
      _ <- sbt.awaitClosed(1)
      _ <- connection.client
      servers <- sbt.servers
    yield assert(servers.size == 2, servers.size.toString)

  "sbt closing the connection after a failed reload makes the next call connect again" in:
    for
      sbt <- FakeSbt.init(failedReloads = Set(1))
      connection <- BspConnection.init(sbt.connector(workspace))
      _ <- connection.client
      _ <- Abort.run(connection.importBuild)
      first <- firstServer(sbt)
      _ <- first.close
      _ <- sbt.awaitClosed(1)
      _ <- connection.client
      servers <- sbt.servers
    yield assert(servers.size == 2, servers.size.toString)

  "calls wait while connecting" in:
    for
      sbt <- FakeSbt.init()
      release <- Latch.init(1)
      connection <- BspConnection.init(release.await.andThen(sbt.connector(workspace)))
      waiting <- Fiber.initUnscoped(connection.client)
      doneBeforeRelease <- waiting.done
      _ <- release.release
      _ <- waiting.get
    yield assert(!doneBeforeRelease)

  "cancelling a waiting call leaves the connection usable" in:
    for
      sbt <- FakeSbt.init()
      release <- Latch.init(1)
      connection <- BspConnection.init(release.await.andThen(sbt.connector(workspace)))
      waiting <- Fiber.initUnscoped(connection.client)
      // Lets `waiting` start waiting.
      _ <- Async.sleep(50.millis)
      _ <- waiting.interrupt
      _ <- release.release
      _ <- connection.client
    yield succeed

  "a failed connection fails calls at once, until import-build reconnects and reloads" in:
    for
      sbt <- FakeSbt.init(failedAttempts = Set(1))
      connection <- BspConnection.init(sbt.connector(workspace))
      failed <- Abort.run(connection.client)
      _ <- connection.importBuild
      _ <- connection.client
      servers <- sbt.servers
      received <- servers.head.received
    yield
      assert(failed.failure == Present(FakeSbt.loadError), failed.toString)
      assert(received.count(_.method == "workspace/reload") == 1, received.toString)

  "import-build reloads a ready build" in:
    for
      sbt <- FakeSbt.init()
      connection <- BspConnection.init(sbt.connector(workspace))
      _ <- connection.client
      _ <- connection.importBuild
      servers <- sbt.servers
      received <- servers.head.received
    yield
      assert(servers.size == 1)
      assert(received.count(_.method == "workspace/reload") == 1, received.toString)

  "onLoad runs after each connect and reload that succeeds, before calls get the client" in:
    for
      sbt <- FakeSbt.init(failedReloads = Set(1))
      loads <- AtomicInt.init
      connection <- BspConnection.init(sbt.connector(workspace), onLoad = _ => loads.incrementAndGet.unit)
      _ <- connection.client
      connected <- loads.get
      _ <- Abort.run(connection.importBuild)
      failedReload <- loads.get
      _ <- connection.importBuild
      reconnected <- loads.get
      _ <- connection.importBuild
      reloaded <- loads.get
    yield assert(
      connected == 1 && failedReload == 1 && reconnected == 2 && reloaded == 3,
      s"$connected, $failedReload, $reconnected, $reloaded"
    )

  "a failed reload fails calls with sbt's error, until import-build reconnects and closes the old connection" in:
    for
      sbt <- FakeSbt.init(failedReloads = Set(1))
      connection <- BspConnection.init(sbt.connector(workspace))
      _ <- connection.client
      reload <- Abort.run(connection.importBuild)
      call <- Abort.run(connection.client)
      _ <- connection.importBuild
      _ <- sbt.awaitClosed(1)
      servers <- sbt.servers
    yield
      assert(reload.failure == Present(FakeSbt.loadError), reload.toString)
      assert(call.failure == reload.failure, call.toString)
      assert(servers.size == 2)

  "a reconnect to a still-broken build fails, because sbt keeps serving the last build it loaded" in:
    for
      sbt <- FakeSbt.init(failedReloads = Set(1, 2))
      connection <- BspConnection.init(sbt.connector(workspace))
      _ <- connection.client
      _ <- Abort.run(connection.importBuild)
      stillBroken <- Abort.run(connection.importBuild)
      _ <- connection.importBuild
      _ <- connection.client
      servers <- sbt.servers
    yield
      assert(stillBroken.failure == Present(FakeSbt.loadError), stillBroken.toString)
      assert(servers.size == 3)

  "a failed reload reports the errors sbt published during it, not earlier ones" in:
    val connector =
      WirePair.init.map: (clientSide, serverSide) =>
        FakeBspServer
          .init(
            serverSide,
            errors = Map("workspace/reload" -> FakeBspServer.sbtError("Type error in expression")),
            beforeCompileReply = _ => Chunk(publishDiagnostics("A.scala", reset = true, "a1")),
            beforeReloadReply = Chunk(publishDiagnostics("build.sbt", reset = true, "not found: foo"))
          )
          .andThen(BspClient.init(clientSide, workspace))
    for
      connection <- BspConnection.init(connector)
      client <- connection.client
      _ <- client.compile(Chunk(BuildTargetId("file:/work/#core/Compile")))
      reload <- Abort.run(connection.importBuild)
    yield assert(
      reload.failure.map(_.message) ==
        Present("Type error in expression\n/work/core/src/main/scala/build.sbt:2:3: not found: foo"),
      reload.toString
    )

  "cancelling import-build still finishes the reload" in:
    for
      release <- Latch.init(1)
      sbt <- FakeSbt.init(holdReply = holdReply("workspace/reload", release))
      connection <- BspConnection.init(sbt.connector(workspace))
      _ <- connection.client
      importing <- Fiber.initUnscoped(connection.importBuild)
      servers <- sbt.servers
      _ <- servers.head.awaitReceived("workspace/reload")
      _ <- importing.interrupt
      cancelled <- importing.getResult
      _ <- release.release
      _ <- connection.client
    yield assert(cancelled.isPanic, cancelled.toString)

  "an import-build during another joins its reload" in:
    for
      release <- Latch.init(1)
      sbt <- FakeSbt.init(holdReply = holdReply("workspace/reload", release))
      connection <- BspConnection.init(sbt.connector(workspace))
      _ <- connection.client
      first <- Fiber.initUnscoped(connection.importBuild)
      servers <- sbt.servers
      _ <- servers.head.awaitReceived("workspace/reload")
      second <- Fiber.initUnscoped(connection.importBuild)
      // Lets `second` find the reload running.
      _ <- Async.sleep(50.millis)
      _ <- release.release
      _ <- first.get
      _ <- second.get
      received <- servers.head.received
    yield assert(received.count(_.method == "workspace/reload") == 1, received.toString)

  "a connector that panics fails calls with the exception's message" in:
    for
      connection <- BspConnection.init(Abort.panic(RuntimeException("sbt crashed")))
      failed <- Abort.run(connection.client)
    yield assert(failed.failure == Present(ConnectionFailed("sbt crashed")), failed.toString)

  "an initialize error fails calls with sbt's message, without the internal-error prefix" in:
    val connector =
      WirePair.init.map: (clientSide, serverSide) =>
        FakeBspServer
          .init(serverSide, errors = Map("build/initialize" -> FakeBspServer.sbtError(FakeSbt.loadError.message)))
          .andThen(BspClient.init(clientSide, workspace))
    for
      connection <- BspConnection.init(connector)
      failed <- Abort.run(connection.client)
    yield assert(failed.failure == Present(FakeSbt.loadError), failed.toString)

  "an initialize error that isn't internal fails calls with its message" in:
    val connector =
      WirePair.init.map: (clientSide, serverSide) =>
        FakeBspServer
          .init(serverSide, errors = Map("build/initialize" -> JsonRpcCustomError(-32000, "server busy")))
          .andThen(BspClient.init(clientSide, workspace))
    for
      connection <- BspConnection.init(connector)
      failed <- Abort.run(connection.client)
    yield assert(failed.failure == Present(ConnectionFailed("server busy")), failed.toString)

  "two concurrent import-builds after a failed reload reconnect once" in:
    for
      sbt <- FakeSbt.init(failedReloads = Set(1))
      connection <- BspConnection.init(sbt.connector(workspace))
      _ <- connection.client
      _ <- Abort.run(connection.importBuild)
      _ <- Async.zip(connection.importBuild, connection.importBuild)
      servers <- sbt.servers
    yield assert(servers.size == 2, servers.size.toString)

  "closing the scope closes the connection" in:
    for
      sbt <- FakeSbt.init()
      _ <- Scope.run(BspConnection.init(sbt.connector(workspace)).map(_.client))
      _ <- sbt.awaitClosed(1)
      servers <- sbt.servers
    yield assert(servers.size == 1)

  "an import-build before any call only connects" in:
    for
      sbt <- FakeSbt.init()
      connection <- BspConnection.init(sbt.connector(workspace))
      _ <- connection.importBuild
      servers <- sbt.servers
      received <- servers.head.received
    yield
      assert(servers.size == 1, servers.size.toString)
      assert(!received.exists(_.method == "workspace/reload"), received.toString)

  "concurrent calls while connecting all get the same client" in:
    for
      sbt <- FakeSbt.init()
      release <- Latch.init(1)
      connection <- BspConnection.init(release.await.andThen(sbt.connector(workspace)))
      waiting <- Kyo.foreach(Chunk.from(1 to 10))(_ => Fiber.initUnscoped(connection.client))
      _ <- release.release
      clients <- Kyo.foreach(waiting)(_.get)
      servers <- sbt.servers
    yield
      assert(clients.forall(_ eq clients.head))
      assert(servers.size == 1, servers.size.toString)

  "a reload that loses sbt fails, and the next import-build reconnects" in:
    for
      attempts <- AtomicInt.init
      connector = attempts.incrementAndGet.map: attempt =>
        WirePair.init.map: (clientSide, serverSide) =>
          FakeBspServer
            .init(
              serverSide,
              holdReply = method => if attempt == 1 && method == "workspace/reload" then serverSide.close else ()
            )
            .andThen(BspClient.init(clientSide, workspace))
      connection <- BspConnection.init(connector)
      _ <- connection.client
      lost <- Abort.run(connection.importBuild)
      _ <- connection.importBuild
      _ <- connection.client
      attempted <- attempts.get
    yield
      assert(lost.failure.isDefined, lost.toString)
      assert(attempted == 2, attempted.toString)

  "a failed reload's message skips warnings" in:
    for result <- reloadFailure(published("file:/work/build.sbt", 2 -> "unused", 1 -> "not found: foo"))
    yield assert(
      result.failure.map(_.message) == Present("Type error in expression\n/work/build.sbt:1:1: not found: foo"),
      result.toString
    )

  "a failed reload's message shows a non-file URI as it is" in:
    for result <- reloadFailure(published("untitled:build.sbt", 1 -> "not found: foo"))
    yield assert(
      result.failure.map(_.message) == Present("Type error in expression\nuntitled:build.sbt:1:1: not found: foo"),
      result.toString
    )

  "a failed reload's message lists errors from several files" in:
    for result <- reloadFailure(
        published("file:/work/build.sbt", 1 -> "not found: foo"),
        published("file:/work/project/Deps.scala", 1 -> "not found: bar")
      )
    yield assert(
      result.failure.map(_.message.split('\n').toSet) == Present(
        Set(
          "Type error in expression",
          "/work/build.sbt:1:1: not found: foo",
          "/work/project/Deps.scala:1:1: not found: bar"
        )
      ),
      result.toString
    )

  "closing the scope while connecting releases the connector's scope" in:
    for
      release <- Latch.init(1)
      sbt <- FakeSbt.init(holdReply = holdReply("build/initialize", release))
      _ <- Scope.run(
        BspConnection
          .init(sbt.connector(workspace))
          .map(connection => Fiber.init(connection.client))
          .andThen(firstServer(sbt))
          .map(_.awaitReceived("build/initialize"))
      )
      _ <- sbt.awaitClosed(1)
    yield succeed

  "a call after the scope closed fails at once and leaves no connection open" in:
    for
      live <- AtomicInt.init
      connector = Scope
        .acquireRelease(live.incrementAndGet)(_ => live.decrementAndGet)
        .andThen(Async.never[BspClient])
      connection <- Scope.run(BspConnection.init(connector))
      failed <- Async.timeout(1.second)(Abort.run(connection.client))
      // Gives a leaked connection time to open.
      _ <- Async.sleep(50.millis)
      _ <- Async.timeout(1.second)(awaitZero(live))
    yield assert(failed.failure == Present(BspConnection.shutDown), failed.toString)

  /** Imports a ready build whose server fails the reload after publishing `diagnostics`. */
  private def reloadFailure(diagnostics: (String, String)*)(using
      Frame
  ): Result[ConnectionFailed, Unit] < (Async & Scope & Abort[ConnectionFailed]) =
    val connector = WirePair.init.map: (clientSide, serverSide) =>
      FakeBspServer
        .init(
          serverSide,
          errors = Map("workspace/reload" -> FakeBspServer.sbtError("Type error in expression")),
          beforeReloadReply = Chunk.from(diagnostics)
        )
        .andThen(BspClient.init(clientSide, workspace))
    for
      connection <- BspConnection.init(connector)
      _ <- connection.client
      result <- Abort.run(connection.importBuild)
    yield result
  end reloadFailure

  /** A `build/publishDiagnostics` resetting `uri`, one diagnostic per (severity, message) at its start. */
  private def published(uri: String, diagnostics: (Int, String)*): (String, String) =
    val items = diagnostics
      .map((severity, message) => s"""{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":1}},
           |"severity":$severity,"message":"$message"}""".stripMargin)
      .mkString("[", ",", "]")
    "build/publishDiagnostics" ->
      s"""{"textDocument":{"uri":"$uri"},"buildTarget":{"uri":"file:/work/#core/Compile"},
         |"reset":true,"diagnostics":$items}""".stripMargin

  private def firstServer(sbt: FakeSbt)(using Frame): FakeBspServer < Async =
    sbt.servers.map:
      _.headOption match
        case Some(server) => server
        case None         => Async.sleep(1.millis).andThen(firstServer(sbt))

  private def awaitZero(counter: AtomicInt)(using Frame): Unit < Async =
    counter.get.map(current => if current == 0 then Kyo.unit else Async.sleep(1.millis).andThen(awaitZero(counter)))

  private def holdReply(held: String, release: Latch)(method: String)(using Frame): Unit < Async =
    if method == held then release.await else ()
end BspConnectionTest
