package kometa.domain

/** The name a definition is imported by, e.g. `kometa.DefaultLimit`. */
opaque type DefinitionName = String

object DefinitionName:
  def apply(value: String): DefinitionName = value

  given CanEqual[DefinitionName, DefinitionName] = CanEqual.derived

  given Ordering[DefinitionName] = Ordering.String

  extension (name: DefinitionName) def value: String = name
