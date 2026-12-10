package kometa.domain

enum FormatStatus derives CanEqual:
  case Finished

  /** sbt failed the command, as on a syntax error. */
  case Failed(message: String)

  /** sbt rejected the scalafmt command, so the build lacks sbt-scalafmt. */
  case PluginMissing
