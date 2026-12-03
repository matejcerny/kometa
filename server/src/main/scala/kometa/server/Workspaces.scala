package kometa.server

import kometa.Build
import kometa.SymbolIndex
import kometa.bsp.BspClient
import kometa.bsp.BspConnection
import kometa.bsp.ConnectionFailed
import kometa.scala3.Scala3Language
import kyo.*

/** How Kometa lists a workspace's modules and compiles them by name. The other tools and scopes always use BSP. */
enum BuildBackend derives CanEqual:
  case Bsp
  // Experimental: the running sbt's own socket.
  case SbtServer

/** A workspace folder as given at launch. */
final case class WorkspaceFolder(path: Path, backend: BuildBackend) derives CanEqual

/** `name` is the folder name, unique among the workspaces. */
final case class Workspace(name: String, path: Path, index: SymbolIndex, bsp: BspConnection, build: Build)

/** The workspaces given at launch, in argument order. */
final class Workspaces private (val all: Chunk[Workspace]):

  /** The innermost workspace holding `file`, a real path. */
  def containing(file: Path): Maybe[Workspace] =
    Maybe.fromOption(
      all.filter(workspace => file.parts.startsWith(workspace.path.parts)).maxByOption(_.path.parts.size)
    )

  /** The workspace with this name, or whose folder this path leads to. */
  def find(nameOrPath: String)(using Frame): Maybe[Workspace] < Sync =
    all.find(_.name == nameOrPath) match
      case Some(named) => Present(named)
      case None        =>
        Abort.recover[FileSystemException](_ => Absent)(
          RealPath.of(Path(nameOrPath)).map(real => Maybe.fromOption(all.find(_.path == real)))
        )

  /** The error for names `find` doesn't know. */
  def unknown(namesOrPaths: Chunk[String]): String =
    s"Unknown workspaces: ${namesOrPaths.mkString(", ")}. Known: ${all.map(_.name).mkString(", ")}."

  /** The line every tool description ends with. */
  def listing: String =
    s"Workspaces: ${all.map(workspace => s"${workspace.name} (${workspace.path})").mkString(", ")}."
end Workspaces

object Workspaces:
  type Connector = Path => BspClient < (Async & Scope & Abort[JsonRpcError | Closed | ConnectionFailed])

  /** Stops a workspace's sbt server. */
  type Shutdown = Path => Unit < (Async & Abort[ConnectionFailed])

  /** Starts indexing every workspace in the background; sbt starts on a workspace's first BSP call.
    *
    * When the scope closes, `shutdown` runs in each workspace whose sbt this process used, unless another running
    * Kometa still uses it.
    */
  def init(folders: Chunk[WorkspaceFolder], connector: Connector, shutdown: Shutdown)(using
      Frame
  ): Workspaces < (Async & Scope) =
    for
      // Registered before the BSP connections, so it runs after they close.
      _ <- Scope.ensure(Async.foreachDiscard(folders)(folder => leave(folder.path, shutdown)))
      all <- Kyo.foreach(folders): folder =>
        val path = folder.path
        for
          build <- AtomicRef.init(Maybe.empty[BuildSources])
          listings <- AtomicRef.init(Map.empty[Path, Chunk[Path]])
          index <- SymbolIndex.init(path, Chunk(Scala3Language), BuildSources.files(path, build, listings))
          bsp <- BspConnection.init(
            join(path).andThen(connector(path)).map(ownSbt(path, _)),
            onLoad = client => BuildSources.refresh(path, client, build)
          )
          build = folder.backend match
            case BuildBackend.Bsp       => BspBuild(bsp)
            case BuildBackend.SbtServer => SbtServerBuild(path)
        yield Workspace(path.name.getOrElse(path.toString), path, index, bsp, build)
    yield Workspaces(all)

  private def join(path: Path)(using Frame): Unit < (Async & Abort[ConnectionFailed]) =
    clientFiles(SbtClients.join(path))

  /** A copied `project/target/active.json` leads sbt to the original folder's server. */
  private def ownSbt(path: Path, client: BspClient)(using
      Frame
  ): BspClient < (Async & Abort[JsonRpcError | Closed | ConnectionFailed]) =
    client.baseFolders.map: folders =>
      if folders.isEmpty || folders.exists(_.parts.startsWith(path.parts)) then client
      else
        val other = folders.minBy(_.parts.size)
        val message = s"The running sbt serves $other, not $path. " +
          s"Delete $path/project/target/active.json, which points at it, then run import-build."
        // Leaving without stopping keeps exit from stopping that sbt.
        clientFiles(SbtClients.leave(path)(stop = Kyo.unit)).andThen(Abort.fail(ConnectionFailed(message)))

  private def clientFiles(update: Unit < (Async & Abort[FileSystemException]))(using
      Frame
  ): Unit < (Async & Abort[ConnectionFailed]) =
    Abort.recover[FileSystemException](error => Abort.fail(ConnectionFailed(error.getMessage)))(update)

  private def leave(path: Path, shutdown: Shutdown)(using Frame): Unit < Async =
    Abort.recover[FileSystemException](error =>
      Log.warn(s"Could not update the sbt client files of $path: ${error.getMessage}")
    ):
      SbtClients.leave(path):
        Log
          .info(s"Stopping sbt in $path")
          .andThen(
            Abort.recover[ConnectionFailed](failed => Log.warn(s"Could not stop sbt in $path: ${failed.message}"))(
              shutdown(path)
            )
          )
end Workspaces
