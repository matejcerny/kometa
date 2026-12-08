package kometa.domain

final case class LogLine(level: LogLevel, message: String) derives CanEqual
