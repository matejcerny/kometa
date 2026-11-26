package kometa.server

import kyo.*
import kyo.test.*

class FileLogTest extends Test[Any]:
  "logs to <start time>-<pid>.log, creating the folder" in:
    for
      parent <- Path.run(Path.tempDir("kometa-log"))
      folder = parent / "state" / "kometa"
      log <- FileLog.init(folder)
      _ <- log.info("first")
      _ <- Log.flush
      names <- names(folder)
    yield
      val pattern = s"""\\d{4}-\\d{2}-\\d{2}T\\d{2}-\\d{2}-\\d{2}-${ProcessHandle.current().pid()}\\.log"""
      assert(names.size == 1 && names.forall(_.matches(pattern)), names.toString)

  "the folder is $XDG_STATE_HOME/kometa" in:
    System
      .let(withStateHome(Present("/state")))(FileLog.folder)
      .map(folder => assert(folder == Path("/state", "kometa"), folder.toString))

  "without $XDG_STATE_HOME, or with it empty or relative, the folder is ~/.local/state/kometa" in:
    for
      unset <- System.let(withStateHome(Absent))(FileLog.folder)
      empty <- System.let(withStateHome(Present("")))(FileLog.folder)
      relative <- System.let(withStateHome(Present("state")))(FileLog.folder)
    yield
      val expected = Path.userPaths.home / ".local" / "state" / "kometa"
      assert(unset == expected && empty == expected && relative == expected, s"$unset $empty $relative")

  "deletes logs last written over 7 days ago, nothing else" in:
    for
      folder <- Path.run(Path.tempDir("kometa-log"))
      now <- Clock.now
      old = (now - 8.days).toJava.toEpochMilli
      recent = (now - 6.days).toJava.toEpochMilli
      files = Chunk("old.log" -> old, "old.log.1" -> old, "recent.log" -> recent, "notes.txt" -> old)
      _ <- Path.run(Kyo.foreachDiscard(files)((name, written) => writeAt(folder / name, written)))
      _ <- FileLog.deleteOld(folder)
      left <- names(folder)
    yield assert(left == Set("recent.log", "notes.txt"), left.toString)

  "a failed delete is logged and the other logs still go" in:
    for
      folder <- Path.run(Path.tempDir("kometa-log"))
      logFolder <- Path.run(Path.tempDir("kometa-log"))
      log <- FileLog.init(logFolder)
      old <- Clock.now.map(now => (now - 8.days).toJava.toEpochMilli)
      // A folder that isn't empty can't be deleted.
      _ <- Path.run(writeAt(folder / "stuck.log" / "inside", old).andThen((folder / "stuck.log").setLastModified(old)))
      _ <- Path.run(writeAt(folder / "old.log", old))
      _ <- Log.let(log)(FileLog.deleteOld(folder))
      _ <- Log.flush
      left <- names(folder)
      text <- read(logFolder, ".log")
    yield assert(left == Set("stuck.log") && text.contains("WARN kometa") && text.contains("stuck.log"), text)
  "a full log moves to the backup and a new one starts" in:
    for
      folder <- Path.run(Path.tempDir("kometa-log"))
      log <- FileLog.init(folder, maxBytes = 100)
      _ <- log.info("first")
      _ <- log.info("second")
      _ <- Log.flush
      current <- read(folder, ".log")
      backup <- read(folder, ".log.1")
    yield assert(backup.contains("first") && current.contains("second") && !current.contains("first"), current)

  "below info nothing is written" in:
    for
      folder <- Path.run(Path.tempDir("kometa-log"))
      log <- FileLog.init(folder)
      _ <- log.debug("hidden")
      _ <- log.warn("shown")
      _ <- Log.flush
      text <- read(folder, ".log")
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
      text <- read(folder, ".log")
    yield assert(text.contains(" INFO bsp -- ") && text.contains("named"), text)

  // The text of the files in `folder` whose names end with `suffix`.
  private def read(folder: Path, suffix: String)(using Frame): String < (Sync & Abort[FileSystemException]) =
    Path
      .runReadOnly(folder.list.map(files => Kyo.foreach(files.filter(_.name.exists(_.endsWith(suffix))))(_.read)))
      .map(_.mkString)

  private def names(folder: Path)(using Frame): Set[String] < (Sync & Abort[FileSystemException]) =
    Path.runReadOnly(folder.list).map(_.flatMap(_.name.toChunk).toSet)

  private def writeAt(file: Path, lastModified: Long)(using Frame): Unit < PathWrite =
    file.write("x").andThen(file.setLastModified(lastModified))

  // The live system, except for $XDG_STATE_HOME.
  private def withStateHome(stateHome: Maybe[String]): System =
    val live = System.live.unsafe
    System(
      new System.Unsafe:
        def env(name: String)(using AllowUnsafe): Maybe[String] =
          if name == "XDG_STATE_HOME" then stateHome else live.env(name)
        def property(name: String)(using AllowUnsafe): Maybe[String] = live.property(name)
        def lineSeparator()(using AllowUnsafe): String = live.lineSeparator()
        def userName()(using AllowUnsafe): String = live.userName()
        def operatingSystem()(using AllowUnsafe): System.OS = live.operatingSystem()
        def architecture()(using AllowUnsafe): System.Arch = live.architecture()
        def availableProcessors()(using AllowUnsafe): Int = live.availableProcessors()
    )
end FileLogTest
