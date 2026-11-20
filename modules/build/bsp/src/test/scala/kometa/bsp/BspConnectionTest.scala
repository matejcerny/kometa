package kometa.bsp

import kyo.*
import kyo.test.*

class BspConnectionTest extends Test[Any]:
  private val workspace = Path("/work")
  private val reloadFails = Map("workspace/reload" -> FakeSbt.loadError.message)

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

  "a failed connection fails calls at once, until import-build reconnects" in {
    for
      sbt <- FakeSbt.init(failedAttempts = Set(1))
      connection <- BspConnection.init(sbt.connector, workspace)
      failed <- Abort.run(connection.client)
      _ <- connection.importBuild
      _ <- connection.client
    yield assert(failed.failure == Present(FakeSbt.loadError), failed.toString)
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
      assert(received.map(_.method).contains("workspace/reload"))
  }

  "a failed reload fails calls with sbt's error, until import-build reconnects and closes the old connection" in {
    for
      sbt <- FakeSbt.init(errors = reloadFails)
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
