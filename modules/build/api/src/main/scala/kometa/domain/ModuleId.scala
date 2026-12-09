package kometa.domain

/** Opaque to tools; each build maps it to its own targets. */
opaque type ModuleId = String

object ModuleId:
  def apply(value: String): ModuleId = value

  given CanEqual[ModuleId, ModuleId] = CanEqual.derived

  extension (id: ModuleId) def value: String = id
