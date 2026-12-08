package kometa.domain

/** Also covers a workspace outside git. */
final case class GitFailed(message: String) derives CanEqual
