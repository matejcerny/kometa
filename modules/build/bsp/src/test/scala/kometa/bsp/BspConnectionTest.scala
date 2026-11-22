package kometa.bsp

import kometa.bsp.FakeBspServer.publishDiagnostics
import kyo.*
import kyo.test.*

class BspConnectionTest extends Test[Any]:
  private val workspace = Path("/work")

  "calls wait while connecting" in {
    for
      sbt <- FakeSbt.init()
      release <- Latch.init(1)
      connection <- BspConnection.init(release.await.andThen(sbt.connector), workspace)
      waiting <- Fiber.initUnscoped(connection.client)
      doneBeforeRelease <- waiting.done
      _ <- release.release
      _ <- waiting.get
    yield assert(!doneBeforeRelease)
  }

  "cancelling a waiting call leaves the connection usable" in {
    for
      sbt <- FakeSbt.init()
      release <- Latch.init(1)
      connection <- BspConnection.init(release.await.andThen(sbt.connector), workspace)
      waiting <- Fiber.initUnscoped(connection.client)
      // Lets `waiting` start waiting.
      _ <- Async.sleep(50.millis)
      _ <- waiting.interrupt
      _ <- release.release
      _ <- connection.client
    yield succeed
  }

  "a failed connection fails calls at once, until import-build reconnects and reloads" in {
    for
      sbt <- FakeSbt.init(failedAttempts = Set(1))
      connection <- BspConnection.init(sbt.connector, workspace)
      failed <- Abort.run(connection.client)
      _ <- connection.importBuild
      _ <- connection.client
      servers <- sbt.servers
      received <- servers.head.received
    yield
      assert(failed.failure == Present(FakeSbt.loadError), failed.toString)
      assert(received.count(_.method == "workspace/reload") == 1, received.toString)
  }

  "import-build reloads a ready build" in {
    for
      sbt <- FakeSbt.init()
      connection <- BspConnection.init(sbt.connector, workspace)
      _ <- connection.client
      _ <- connection.importBuild
      servers <- sbt.servers
      received <- servers.head.received
    yield
      assert(servers.size == 1)
      assert(received.count(_.method == "workspace/reload") == 1, received.toString)
  }

  "a failed reload fails calls with sbt's error, until import-build reconnects and closes the old connection" in {
    for
      sbt <- FakeSbt.init(failedReloads = Set(1))
      connection <- BspConnection.init(sbt.connector, workspace)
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
  }

  "a reconnect to a still-broken build fails, because sbt keeps serving the last build it loaded" in {
    for
      sbt <- FakeSbt.init(failedReloads = Set(1, 2))
      connection <- BspConnection.init(sbt.connector, workspace)
      _ <- connection.client
      _ <- Abort.run(connection.importBuild)
      stillBroken <- Abort.run(connection.importBuild)
      _ <- connection.importBuild
      _ <- connection.client
      servers <- sbt.servers
    yield
      assert(stillBroken.failure == Present(FakeSbt.loadError), stillBroken.toString)
      assert(servers.size == 3)
  }

  "a failed reload reports the errors sbt published during it, not earlier ones" in {
    val connector =
      WirePair.init.map((clientSide, serverSide) =>
        FakeBspServer
          .init(
            serverSide,
            errors = Map("workspace/reload" -> FakeBspServer.sbtError("Type error in expression")),
            beforeCompileReply = originIds => Chunk(publishDiagnostics("A.scala", originIds.last, reset = true, "a1")),
            beforeReloadReply = Chunk(publishDiagnostics("build.sbt", originId = "", reset = true, "not found: foo"))
          )
          .andThen(clientSide)
      )
    for
      connection <- BspConnection.init(connector, workspace)
      client <- connection.client
      _ <- client.compile(Chunk(BuildTargetId("file:/work/#core/Compile")))
      reload <- Abort.run(connection.importBuild)
    yield assert(
      reload.failure.map(_.message) ==
        Present("Type error in expression\n/work/core/src/main/scala/build.sbt:2:3: not found: foo"),
      reload.toString
    )
  }

  "cancelling import-build still finishes the reload" in {
    for
      release <- Latch.init(1)
      sbt <- FakeSbt.init(holdReply = holdReload(release))
      connection <- BspConnection.init(sbt.connector, workspace)
      _ <- connection.client
      importing <- Fiber.initUnscoped(connection.importBuild)
      servers <- sbt.servers
      _ <- servers.head.awaitReceived("workspace/reload")
      _ <- importing.interrupt
      cancelled <- importing.getResult
      _ <- release.release
      _ <- connection.client
    yield assert(cancelled.isPanic, cancelled.toString)
  }

  "an import-build during another joins its reload" in {
    for
      release <- Latch.init(1)
      sbt <- FakeSbt.init(holdReply = holdReload(release))
      connection <- BspConnection.init(sbt.connector, workspace)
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
  }

  "a connector that panics fails calls with the exception's message" in {
    for
      connection <- BspConnection.init(Abort.panic(RuntimeException("sbt crashed")), workspace)
      failed <- Abort.run(connection.client)
    yield assert(failed.failure == Present(ConnectionFailed("sbt crashed")), failed.toString)
  }

  "an initialize error fails calls with sbt's message, without the internal-error prefix" in {
    val connector =
      WirePair.init.map((clientSide, serverSide) =>
        FakeBspServer
          .init(serverSide, errors = Map("build/initialize" -> FakeBspServer.sbtError(FakeSbt.loadError.message)))
          .andThen(clientSide)
      )
    for
      connection <- BspConnection.init(connector, workspace)
      failed <- Abort.run(connection.client)
    yield assert(failed.failure == Present(FakeSbt.loadError), failed.toString)
  }

  "two concurrent import-builds after a failed reload reconnect once" in {
    for
      sbt <- FakeSbt.init(failedReloads = Set(1))
      connection <- BspConnection.init(sbt.connector, workspace)
      _ <- connection.client
      _ <- Abort.run(connection.importBuild)
      _ <- Async.zip(connection.importBuild, connection.importBuild)
      servers <- sbt.servers
    yield assert(servers.size == 2, servers.size.toString)
  }

  "closing the scope closes the connection" in {
    for
      sbt <- FakeSbt.init()
      _ <- Scope.run(BspConnection.init(sbt.connector, workspace).map(_.client))
      _ <- sbt.awaitClosed(1)
      servers <- sbt.servers
    yield assert(servers.size == 1)
  }

  private def holdReload(release: Latch)(method: String)(using Frame): Unit < Async =
    if method == "workspace/reload" then release.await else ()
end BspConnectionTest
