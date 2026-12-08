package kometa.domain

/** What picking a module by name reads. `baseName` is the name without its project's platform suffix. */
trait Named:
  def name: String
  def baseName: String
  def platform: Platform
