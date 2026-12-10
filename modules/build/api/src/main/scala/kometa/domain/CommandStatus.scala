package kometa.domain

enum CommandStatus derives CanEqual:
  case Finished

  /** sbt failed the command, as when a task fails. */
  case Failed(message: String)

  /** sbt rejected the command line, as it does an unknown command. */
  case Rejected
