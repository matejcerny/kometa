package kometa.server

import kometa.domain.{ ModuleClasspath, ScalaSources, SourcesJar }
import kometa.server.domain.{ SavedClasspaths, SavedJar, SavedList, SavedSources }
import kyo.*

/** Each workspace's sources jars and module classpaths from its last fetch, and module sources from its last load, kept
  * across launches.
  */
object SavedJars:

  /** Empty when the list is missing, unreadable or written by another workspace. */
  def read(cacheFolder: Path, workspace: Path)(using Frame): Chunk[SourcesJar] < Sync =
    load[SavedList](jarsFolder(cacheFolder), workspace)(_.workspace).map(
      _.fold(Chunk.empty)(_.jars.map(saved => SourcesJar(Path(saved.path), saved.artifact, saved.version)))
    )

  def write(cacheFolder: Path, workspace: Path, jars: Chunk[SourcesJar])(using Frame): Unit < Sync =
    val saved = SavedList(workspace.toString, jars.map(jar => SavedJar(jar.path.toString, jar.artifact, jar.version)))
    save(jarsFolder(cacheFolder), workspace, saved)

  /** Empty when the list is missing, unreadable or written by another workspace. */
  def readClasspaths(cacheFolder: Path, workspace: Path)(using Frame): Chunk[ModuleClasspath] < Sync =
    load[SavedClasspaths](classpathsFolder(cacheFolder), workspace)(_.workspace).map(_.fold(Chunk.empty)(_.modules))

  def writeClasspaths(cacheFolder: Path, workspace: Path, classpaths: Chunk[ModuleClasspath])(using
      Frame
  ): Unit < Sync =
    save(classpathsFolder(cacheFolder), workspace, SavedClasspaths(workspace.toString, classpaths))

  /** Empty when the list is missing, unreadable or written by another workspace. */
  def readSources(cacheFolder: Path, workspace: Path)(using Frame): Chunk[ScalaSources] < Sync =
    load[SavedSources](sourcesFolder(cacheFolder), workspace)(_.workspace).map(_.fold(Chunk.empty)(_.modules))

  def writeSources(cacheFolder: Path, workspace: Path, sources: Chunk[ScalaSources])(using Frame): Unit < Sync =
    save(sourcesFolder(cacheFolder), workspace, SavedSources(workspace.toString, sources))

  private def load[A: Schema](folder: Path, workspace: Path)(owner: A => String)(using Frame): Maybe[A] < Sync =
    Abort.recover[FileSystemException](_ => Absent):
      Path
        .runReadOnly(file(folder, workspace).read)
        .map(text => Json.decode[A](text).toMaybe.filter(owner(_) == workspace.toString))

  /** Writes a temporary file first, so readers in other processes never see a partial one. A failure is logged. */
  private def save[A: Schema](folder: Path, workspace: Path, saved: A)(using Frame): Unit < Sync =
    val target = file(folder, workspace)
    Abort.recover[FileSystemException](error => Log.warn(s"Could not write $target: ${error.getMessage}")):
      Random.nextLong.map: random =>
        val temporary = folder / s"${target.name.getOrElse("workspace")}.${random.toHexString}.tmp"
        Path.run(
          temporary
            .write(Json.encode(saved))
            .andThen(temporary.move(target, Path.MoveOptions(replace = Path.Replace.Existing)))
        )

  private def jarsFolder(cacheFolder: Path): Path = cacheFolder / "workspaces"

  private def classpathsFolder(cacheFolder: Path): Path = cacheFolder / "classpaths"

  private def sourcesFolder(cacheFolder: Path): Path = cacheFolder / "sources"

  /** Workspaces of the same name in other folders rarely share a file; `load` checks the owner. */
  private def file(folder: Path, workspace: Path): Path =
    val name = workspace.name.getOrElse("workspace")
    folder / s"$name-${workspace.toString.hashCode.toHexString}.json"
end SavedJars
