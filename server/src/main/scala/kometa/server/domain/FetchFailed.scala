package kometa.server.domain

/** `cs` is missing, or couldn't fetch an artifact. */
private[server] final case class FetchFailed(message: String) derives CanEqual
