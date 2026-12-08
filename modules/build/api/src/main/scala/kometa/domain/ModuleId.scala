package kometa.domain

/** Opaque to tools; each build maps it to its own targets. */
final case class ModuleId(value: String) derives CanEqual
