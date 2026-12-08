package kometa.server

import kyo.*

object TestSystem:
  /** The live system, except that the environment variable `name` is `value`. */
  def withEnv(name: String, value: Maybe[String]): System =
    val live = System.live.unsafe
    System(
      new System.Unsafe:
        def env(variable: String)(using AllowUnsafe): Maybe[String] =
          if variable == name then value else live.env(variable)
        def property(name: String)(using AllowUnsafe): Maybe[String] = live.property(name)
        def lineSeparator()(using AllowUnsafe): String = live.lineSeparator()
        def userName()(using AllowUnsafe): String = live.userName()
        def operatingSystem()(using AllowUnsafe): System.OS = live.operatingSystem()
        def architecture()(using AllowUnsafe): System.Arch = live.architecture()
        def availableProcessors()(using AllowUnsafe): Int = live.availableProcessors()
    )
end TestSystem
