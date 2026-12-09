package kometa.domain

/** A module as list-modules shows it. `isSbtBuild` marks the build definition (`project/`), `isTest` a test
  * configuration.
  */
final case class Module(
    id: ModuleId,
    name: ModuleName,
    baseName: String,
    platform: Platform,
    isSbtBuild: Boolean,
    isTest: Boolean
) extends Named derives CanEqual
