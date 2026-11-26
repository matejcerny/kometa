package kometa.server

import kometa.SymbolIndex
import kometa.bsp.BspClient
import kometa.bsp.BspConnection
import kometa.bsp.ConnectionFailed
import kometa.scala3.Scala3Language
import kyo.*

/** `name` is the folder name, unique among the workspaces. */
final case class Workspace(name: String, path: Path, index: SymbolIndex, bsp: BspConnection)

/** The workspaces given at launch, in argument order. */
final class Workspaces private (val all: Chunk[Workspace]):

  /** The innermost workspace holding `file`, a real path. */
  def containing(file: Path): Maybe[Workspace] =
    Maybe.fromOption(
      all.filter(workspace => file.parts.startsWith(workspace.path.parts)).maxByOption(_.path.parts.size)
    )

  /** The workspace with this name or real path. */
  def find(nameOrPath: String): Maybe[Workspace] =
    Maybe.fromOption(all.find(workspace => workspace.name == nameOrPath || workspace.path.toString == nameOrPath))

  /** The error for names `find` doesn't know. */
  def unknown(namesOrPaths: Chunk[String]): String =
    s"Unknown workspaces: ${namesOrPaths.mkString(", ")}. Known: ${all.map(_.name).mkString(", ")}."

  /** The line every tool description ends with. */
  def listing: String =
    s"Workspaces: ${all.map(workspace => s"${workspace.name} (${workspace.path})").mkString(", ")}."
end Workspaces

object Workspaces:
  type Connector = Path => BspClient < (Async & Scope & Abort[JsonRpcError | Closed | ConnectionFailed])

  /** Starts indexing every workspace in the background; sbt starts on a workspace's first BSP call. */
  def init(paths: Chunk[Path], connector: Connector)(using Frame): Workspaces < (Async & Scope) =
    Kyo
      .foreach(paths): path =>
        for
          index <- SymbolIndex.init(path, Chunk(Scala3Language))
          bsp <- BspConnection.init(connector(path))
        yield Workspace(path.name.getOrElse(path.toString), path, index, bsp)
      .map(Workspaces(_))
