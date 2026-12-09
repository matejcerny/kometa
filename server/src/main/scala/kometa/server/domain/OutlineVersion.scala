package kometa.server.domain

/** Bumped when an unchanged jar's outline changes. */
private[server] opaque type OutlineVersion = Int

private[server] object OutlineVersion:
  def apply(value: Int): OutlineVersion = value

  given CanEqual[OutlineVersion, OutlineVersion] = CanEqual.derived

  extension (self: OutlineVersion) def value: Int = self
