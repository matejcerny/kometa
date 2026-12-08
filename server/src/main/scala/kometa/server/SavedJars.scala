package kometa.server

import kometa.SourcesJar
import kyo.*

/** Each workspace's sources jars from its last fetch, kept across launches. */
object SavedJars:
  final private case class SavedJar(path: String, artifact: String, version: Maybe[String]) derives Schema
  final private case class SavedList(workspace: String, jars: Chunk[SavedJar]) derives Schema

  /** Empty when the list is missing, unreadable or written by another workspace. */
  def read(cacheFolder: Path, workspace: Path)(using Frame): Chunk[SourcesJar] < Sync =
    Abort.recover[FileSystemException](_ => Chunk.empty):
      Path
        .runReadOnly(file(cacheFolder, workspace).read)
        .map: text =>
          Json
            .decode[SavedList](text)
            .toMaybe
            .filter(_.workspace == workspace.toString)
            .fold(Chunk.empty)(_.jars.map(saved => SourcesJar(Path(saved.path), saved.artifact, saved.version)))

  /** Writes a temporary file first, so readers in other processes never see a partial one. A failure is logged. */
  def write(cacheFolder: Path, workspace: Path, jars: Chunk[SourcesJar])(using Frame): Unit < Sync =
    val target = file(cacheFolder, workspace)
    val saved = SavedList(workspace.toString, jars.map(jar => SavedJar(jar.path.toString, jar.artifact, jar.version)))
    Abort.recover[FileSystemException](error => Log.warn(s"Could not write $target: ${error.getMessage}")):
      Random.nextLong.map: random =>
        val temporary = folder(cacheFolder) / s"${target.name.getOrElse("workspace")}.${random.toHexString}.tmp"
        Path.run(
          temporary
            .write(Json.encode(saved))
            .andThen(temporary.move(target, Path.MoveOptions(replace = Path.Replace.Existing)))
        )

  private def folder(cacheFolder: Path): Path = cacheFolder / "workspaces"

  /** Workspaces of the same name in other folders rarely share a file; `read` checks the owner. */
  private def file(cacheFolder: Path, workspace: Path): Path =
    val name = workspace.name.getOrElse("workspace")
    folder(cacheFolder) / s"$name-${workspace.toString.hashCode.toHexString}.json"
end SavedJars
