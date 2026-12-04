package kometa.server

import kometa.TestRepository.*
import kyo.*
import kyo.test.*

class SbtClientsTest extends Test[Any]:

  "joining waits until a leaving Kometa has stopped sbt" in:
    for
      repository <- gitRepository
      _ <- SbtClients.join(repository)
      _ <- SbtClients.start(repository)(boot(repository))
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

  "leaving stops the sbt a start booted, even when the start then failed" in:
    for
      succeeded <- gitRepository
      failed <- gitRepository
      stopped <- AtomicRef.init(Chunk.empty[Path])
      _ <- SbtClients.join(succeeded)
      _ <- SbtClients.start(succeeded)(boot(succeeded))
      _ <- leave(succeeded, stopped)
      _ <- SbtClients.join(failed)
      started <- Abort.run[String](SbtClients.start(failed)(boot(failed).andThen(Abort.fail("no BSP"))))
      _ <- leave(failed, stopped)
      stoppedIn <- stopped.get
    yield assert(started == Result.fail("no BSP") && stoppedIn == Chunk(succeeded, failed), s"$started\n$stoppedIn")

  "leaving leaves running an sbt that was running before the start, or that replaced the one it booted" in:
    for
      running <- gitRepository
      replaced <- gitRepository
      stopped <- AtomicRef.init(Chunk.empty[Path])
      _ <- boot(running)
      _ <- SbtClients.join(running)
      // sbt answers, so the start boots none.
      _ <- SbtClients.start(running)(Kyo.unit)
      _ <- leave(running, stopped)
      _ <- SbtClients.join(replaced)
      _ <- SbtClients.start(replaced)(boot(replaced))
      // Another sbt wrote active.json since.
      now <- Clock.now
      _ <- Path.run((replaced / activeJson).setLastModified((now - 1.hour).toDuration.toMillis))
      _ <- leave(replaced, stopped)
      stoppedIn <- stopped.get
    yield assert(stoppedIn.isEmpty, stoppedIn.toString)

  private val activeJson = "project/target/active.json"

  /** Writes active.json, as a booting sbt does. */
  private def boot(repository: Path)(using Frame): Unit < (Sync & Abort[FileSystemException]) =
    write(repository, activeJson, text = "{}")

  private def leave(repository: Path, stopped: AtomicRef[Chunk[Path]])(using
      Frame
  ): Unit < (Async & Abort[FileSystemException]) =
    SbtClients.leave(repository)(stopped.updateAndGet(_.append(repository)).unit)
end SbtClientsTest
