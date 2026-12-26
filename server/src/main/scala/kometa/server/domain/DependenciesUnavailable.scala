package kometa.server.domain

import DependenciesUnavailable.Recovery
import kyo.*

/** The dependency index's DB `database` can't be opened, read or written, for `reason`. */
private[server] final case class DependenciesUnavailable(database: Path, reason: String, recovery: Recovery)
    derives CanEqual:
  def message: String =
    val action = recovery match
      case Recovery.Retry   => "Try again in a moment."
      case Recovery.Restart => "Restart Kometa in a moment."
      case Recovery.Rebuild => "Delete it and restart Kometa, which rebuilds it."
    s"Dependency results are unavailable: Kometa can't use $database ($reason). $action"

private[server] object DependenciesUnavailable:
  enum Recovery derives CanEqual:
    case Retry, Restart, Rebuild
