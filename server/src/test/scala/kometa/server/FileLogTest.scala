package kometa.server

import kyo.*
import kyo.test.*

class FileLogTest extends Test[Any]:
  "a full log moves to the backup and a new one starts" in:
    for
      folder <- Path.run(Path.tempDir("kometa-log"))
      log <- FileLog.init(folder, maxBytes = 100)
      _ <- log.info("first")
      _ <- log.info("second")
      _ <- Log.flush
      current <- Path.runReadOnly((folder / "kometa.log").read)
      backup <- Path.runReadOnly((folder / "kometa.log.1").read)
    yield assert(backup.contains("first") && current.contains("second") && !current.contains("first"), current)

  "below info nothing is written" in:
    for
      folder <- Path.run(Path.tempDir("kometa-log"))
      log <- FileLog.init(folder)
      _ <- log.debug("hidden")
      _ <- log.warn("shown")
      _ <- Log.flush
      text <- Path.runReadOnly((folder / "kometa.log").read)
    yield assert(text.contains("WARN") && !text.contains("hidden"), text)
end FileLogTest
