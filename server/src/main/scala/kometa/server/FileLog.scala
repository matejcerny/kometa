package kometa.server

import java.io.PrintWriter
import java.io.StringWriter
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path as JavaPath
import java.time.ZoneOffset
import java.time.format.DateTimeFormatter
import kyo.*

/** Appends log lines to a file; past `maxBytes` it becomes the backup and a new file starts. */
final private class FileLog(file: Path, backup: Path, maxBytes: Long, val name: String, val level: Log.Level)
    extends Log.Unsafe:
  def withName(name: String): Log.Unsafe = FileLog(file, backup, maxBytes, name, level)

  def trace(msg: => String)(using frame: Frame, allow: AllowUnsafe): Unit = write(Log.Level.trace, msg, Absent)
  def trace(msg: => String, t: => Throwable)(using frame: Frame, allow: AllowUnsafe): Unit =
    write(Log.Level.trace, msg, Present(t))
  def debug(msg: => String)(using frame: Frame, allow: AllowUnsafe): Unit = write(Log.Level.debug, msg, Absent)
  def debug(msg: => String, t: => Throwable)(using frame: Frame, allow: AllowUnsafe): Unit =
    write(Log.Level.debug, msg, Present(t))
  def info(msg: => String)(using frame: Frame, allow: AllowUnsafe): Unit = write(Log.Level.info, msg, Absent)
  def info(msg: => String, t: => Throwable)(using frame: Frame, allow: AllowUnsafe): Unit =
    write(Log.Level.info, msg, Present(t))
  def warn(msg: => String)(using frame: Frame, allow: AllowUnsafe): Unit = write(Log.Level.warn, msg, Absent)
  def warn(msg: => String, t: => Throwable)(using frame: Frame, allow: AllowUnsafe): Unit =
    write(Log.Level.warn, msg, Present(t))
  def error(msg: => String)(using frame: Frame, allow: AllowUnsafe): Unit = write(Log.Level.error, msg, Absent)
  def error(msg: => String, t: => Throwable)(using frame: Frame, allow: AllowUnsafe): Unit =
    write(Log.Level.error, msg, Present(t))

  // Failed writes are dropped; a logger has nowhere to report them.
  private def write(entryLevel: Log.Level, message: => String, error: Maybe[Throwable])(using
      frame: Frame,
      allow: AllowUnsafe
  ): Unit =
    if entryLevel.enabled(level) then
      val time = Clock.live.unsafe.now().show
      val heading = s"$time ${entryLevel.toString.toUpperCase} $name -- [${frame.position.show}] $message\n"
      val text = heading + error.fold("")(FileLog.stackTrace)
      FileLog.synchronized:
        if file.unsafe.size().exists(_ + text.getBytes(UTF_8).length > maxBytes) then
          val _ = file.unsafe.move(backup, Path.MoveOptions(replace = Path.Replace.Existing))
        val _ = file.unsafe.append(text)
end FileLog

private[server] object FileLog:
  private val fileTime = DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH-mm-ss").withZone(ZoneOffset.UTC)

  /** `$XDG_STATE_HOME/kometa`, by default `~/.local/state/kometa`; relative values are ignored per XDG. */
  def folder(using Frame): Path < Sync =
    System
      .env[String]("XDG_STATE_HOME")
      .map(_.filter(JavaPath.of(_).isAbsolute).fold(Path.userPaths.home / ".local" / "state")(Path(_)) / "kometa")

  /** Logs at info and above to `<start time>-<pid>.log` in `folder`, start time in UTC. */
  def init(folder: Path, maxBytes: Long = 1_000_000)(using Frame): Log < (Sync & Abort[FileSystemException]) =
    for
      start <- Clock.now
      pid <- Sync.defer(ProcessHandle.current().pid())
      _ <- Path.run(folder.mkDir)
      name = s"${fileTime.format(start.toJava)}-$pid.log"
    yield Log(FileLog(folder / name, folder / s"$name.1", maxBytes, "kometa", Log.Level.info))

  /** Deletes the logs in `folder` last written over 7 days ago; failures are logged and skipped. */
  def deleteOld(folder: Path)(using Frame): Unit < Sync =
    Clock.now.map: now =>
      val cutoff = (now - 7.days).toJava.toEpochMilli
      warnOnFailure(s"Could not list old logs in $folder"):
        Path
          .runReadOnly(folder.list)
          .map: files =>
            Kyo.foreachDiscard(files.filter(_.name.exists(name => name.endsWith(".log") || name.endsWith(".log.1")))):
              file =>
                warnOnFailure(s"Could not delete old log $file"):
                  Path.run(file.stat.map(stat => if stat.lastModifiedMs < cutoff then file.remove.unit else Kyo.unit))

  private def warnOnFailure(what: String)(effect: => Unit < (Sync & Abort[FileSystemException]))(using
      Frame
  ): Unit < Sync =
    Abort.recover[FileSystemException](error => Log.warn(s"$what: ${error.getMessage}"))(effect)

  private def stackTrace(error: Throwable): String =
    val writer = StringWriter()
    error.printStackTrace(PrintWriter(writer))
    writer.toString
end FileLog
