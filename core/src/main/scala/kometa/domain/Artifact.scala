package kometa.domain

/** A dependency's artifact name, e.g. `cats-effect_3`. */
opaque type Artifact = String

object Artifact:
  def apply(value: String): Artifact = value

  given CanEqual[Artifact, Artifact] = CanEqual.derived

  extension (artifact: Artifact) def value: String = artifact
