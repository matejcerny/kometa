package kometa.server

import kometa.TestRepository.*
import kyo.*
import kyo.test.*

class SbtClientsTest extends Test[Any]:

  "joining waits until a leaving Kometa has stopped sbt" in:
    for
      repository <- gitRepository
      _ <- SbtClients.join(repository)
      stopping <- Latch.init(1)
      stopped <- Latch.init(1)
      leaving <- Fiber.init(SbtClients.leave(repository)(stopping.release.andThen(stopped.await)))
      _ <- stopping.await
      joining <- Fiber.init(SbtClients.join(repository))
      _ <- Async.sleep(200.millis)
      joinedWhileStopping <- joining.done
      _ <- stopped.release
      _ <- leaving.get
      _ <- joining.get
    yield assert(!joinedWhileStopping)
end SbtClientsTest
