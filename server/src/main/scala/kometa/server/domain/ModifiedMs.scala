package kometa.server.domain

/** A jar's last modified time, in epoch milliseconds. */
private[server] opaque type ModifiedMs = Long

private[server] object ModifiedMs:
  def apply(value: Long): ModifiedMs = value

  given CanEqual[ModifiedMs, ModifiedMs] = CanEqual.derived

  extension (self: ModifiedMs) def value: Long = self
