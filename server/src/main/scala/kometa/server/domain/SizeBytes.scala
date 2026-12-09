package kometa.server.domain

/** A jar's size in bytes. */
private[server] opaque type SizeBytes = Long

private[server] object SizeBytes:
  def apply(value: Long): SizeBytes = value

  given CanEqual[SizeBytes, SizeBytes] = CanEqual.derived

  extension (self: SizeBytes) def value: Long = self
