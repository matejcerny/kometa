package kometa.domain

/** The build couldn't answer; `message` is the tool error. */
final case class BuildFailure(message: String) derives CanEqual
