package kometa.sbt.domain

/** sbt could not be reached, or its build failed to load. */
final case class ConnectionFailed(message: String) derives CanEqual
