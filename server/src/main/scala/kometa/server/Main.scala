package kometa.server

import kyo.*

final case class UsageError(message: String) derives CanEqual

object Main extends KyoApp:
  run(workspace(args).map(KometaServer.serve))

  private[server] def workspace(arguments: Chunk[String])(using
      Frame
  ): Path < (Sync & Abort[UsageError | FileSystemException]) =
    arguments match
      case Seq()                      => Path.cwd.map(folder => Path.runReadOnly(folder.realPath))
      case Seq("--workspace", folder) => Path.runReadOnly(Path(folder).realPath)
      case _                          => Abort.fail(UsageError("Usage: kometa [--workspace <dir>]"))
