package kometa.bsp

import kyo.*
import kyo.test.*

class SbtConnectorTest extends Test[Any]:
  "sbt before 1.4 is rejected" in {
    for
      old <- checkVersion("1.3.13")
      ancient <- checkVersion("0.13.18")
    yield
      assert(old.failure == Present(ConnectionFailed("sbt 1.3 has no BSP; use sbt 1.4+")), old.toString)
      assert(ancient.failure == Present(ConnectionFailed("sbt 0.13 has no BSP; use sbt 1.4+")), ancient.toString)
  }

  private def checkVersion(version: String)(using
      Frame
  ): Result[ConnectionFailed, Unit] < (Sync & Scope & Abort[FileSystemException]) =
    for
      workspace <- Path.run(Path.tempDir("kometa-sbt-version"))
      properties = workspace / "project" / "build.properties"
      _ <- Path.run(properties.write(s"sbt.version=$version\n", Path.WriteOptions(createFolders = true)))
      result <- Abort.run[ConnectionFailed](SbtConnector.checkVersion(workspace))
    yield result
end SbtConnectorTest
