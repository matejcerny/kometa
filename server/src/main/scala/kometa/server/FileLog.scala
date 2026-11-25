package kometa.server

import java.io.PrintWriter
import java.io.StringWriter
import java.nio.charset.StandardCharsets.UTF_8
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
  /** Logs at info and above to `kometa.log` in `folder`, which git ignores. */
  def init(folder: Path, maxBytes: Long = 1_000_000)(using Frame): Log < (Sync & Abort[FileSystemException]) =
    Path
      .run((folder / ".gitignore").write("*\n"))
      .andThen(Log(FileLog(folder / "kometa.log", folder / "kometa.log.1", maxBytes, "kometa", Log.Level.info)))

  private def stackTrace(error: Throwable): String =
    val writer = StringWriter()
    error.printStackTrace(PrintWriter(writer))
    writer.toString
