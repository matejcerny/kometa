package kometa.server

import java.nio.file.Path as JavaPath
import kyo.*

private[server] object Xdg:
  /** `$variable/kometa`, or `default/kometa` when the variable is unset, empty or relative; XDG ignores relative ones.
    */
  def folder(variable: String, default: Path)(using Frame): Path < Sync =
    System.env[String](variable).map(_.filter(JavaPath.of(_).isAbsolute).fold(default)(Path(_)) / "kometa")
