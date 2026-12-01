package kometa.server

private[server] object Pid:
  def current: Int = ProcessHandle.current().pid().toInt

  def isAlive(pid: Int): Boolean = ProcessHandle.of(pid.toLong).filter(_.isAlive).isPresent
