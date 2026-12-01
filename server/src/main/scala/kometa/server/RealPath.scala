package kometa.server

import kyo.*

/** Scala Native's `toRealPath` reports permission denied as not found; `exists` tells them apart. */
private[server] object RealPath:
  def of(path: Path)(using Frame): Path < (Sync & Abort[FileSystemException]) =
    Abort.recover[FileSystemException] {
      case missing: FileNotFoundException => Path.runReadOnly(path.exists).andThen(Abort.fail(missing))
      case other                          => Abort.fail(other)
    }(Path.runReadOnly(path.realPath))
