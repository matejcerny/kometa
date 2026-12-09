package kometa.domain

/** A module's display name, e.g. `coreJS`. */
opaque type ModuleName = String

object ModuleName:
  def apply(value: String): ModuleName = value

  given CanEqual[ModuleName, ModuleName] = CanEqual.derived

  given Ordering[ModuleName] = Ordering.String

  extension (name: ModuleName) def value: String = name
