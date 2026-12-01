package kometa.server

import scala.scalanative.libc.errno.errno
import scala.scalanative.posix.errno.EPERM
import scala.scalanative.posix.signal.kill
import scala.scalanative.posix.unistd.getpid

/** Scala Native's `ProcessHandle.current` and `ProcessHandle.of` throw. */
private[server] object Pid:
  def current: Int = getpid()

  /** Non-positive IDs would probe process groups; `EPERM` means another user's process. */
  def isAlive(pid: Int): Boolean = pid > 0 && (kill(pid, 0) == 0 || errno == EPERM)
