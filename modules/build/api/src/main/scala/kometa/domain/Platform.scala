package kometa.domain

import kyo.*

enum Platform derives CanEqual:
  case Jvm, Js, Native

object Platform:
  /** An sbt project id ending in a platform suffix, then an optional Scala version, as in `coreJS2_13`. */
  private val suffixed = """(.*?)(JVM|JS|Native)((?:\d+(?:_\d+)*)?)""".r

  /** The platform `name`'s suffix names: JS for `coreJS2_13`, Absent for `core` and `jsonJSONs`. */
  def fromSuffix(name: String): Maybe[Platform] =
    name match
      case suffixed(_, "JVM", _)    => Present(Platform.Jvm)
      case suffixed(_, "JS", _)     => Present(Platform.Js)
      case suffixed(_, "Native", _) => Present(Platform.Native)
      case _                        => Absent

  /** `project` without its platform suffix: `core2_13` for `coreJS2_13`, Absent for `core`. */
  def unsuffixed(project: String): Maybe[String] =
    project match
      case suffixed(base, _, scalaVersion) => Present(base + scalaVersion)
      case _                               => Absent
end Platform
