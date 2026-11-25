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

  "each method writes at its own level, with the throwable's stack trace" in:
    val boom = RuntimeException("boom")
    for
      folder <- Path.run(Path.tempDir("kometa-log"))
      log = Log(FileLog(folder / "kometa.log", folder / "kometa.log.1", 1_000_000, "kometa", Log.Level.trace))
      _ <- log.trace("trace")
      _ <- log.trace("trace thrown", boom)
      _ <- log.debug("debug")
      _ <- log.debug("debug thrown", boom)
      _ <- log.info("info")
      _ <- log.info("info thrown", boom)
      _ <- log.warn("warn")
      _ <- log.warn("warn thrown", boom)
      _ <- log.error("error")
      _ <- log.error("error thrown", boom)
      _ <- Log.flush
      text <- Path.runReadOnly((folder / "kometa.log").read)
    yield
      val headings = text.linesIterator.filter(_.contains(" kometa -- ")).map(_.split(" ", 3)(1)).toList
      val levels = List("TRACE", "DEBUG", "INFO", "WARN", "ERROR")
      assert(headings == levels.flatMap(level => List(level, level)), text)
      assert(text.split("java.lang.RuntimeException: boom", -1).length == 6, text)
    end for

  "a logger derived by name writes to the same file under that name" in:
    for
      folder <- Path.run(Path.tempDir("kometa-log"))
      log <- FileLog.init(folder)
      _ <- Log.let(log)(Log.let("bsp")(Log.info("named")))
      _ <- Log.flush
      text <- Path.runReadOnly((folder / "kometa.log").read)
    yield assert(text.contains(" INFO bsp -- ") && text.contains("named"), text)
end FileLogTest
