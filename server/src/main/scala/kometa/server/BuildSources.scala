package kometa.server

import kometa.GitFailed
import kometa.GitFiles
import kometa.bsp.BspClient
import kometa.bsp.SourceEntry
import kyo.*

/** The source entries of a loaded build's modules, except the sbt build's. Paths are real paths. */
final private[server] case class BuildSources(scala3: Chunk[SourceEntry], scala2: Chunk[SourceEntry]):

  /** Held by a Scala 2 module and by no other. */
  def scala2Only(file: Path): Boolean = scala2.exists(_.contains(file)) && !scala3.exists(_.contains(file))

private[server] object BuildSources:

  /** The files to index, relative to `workspace`: git's, plus, once `build` is known, generated Scala 3 sources, minus
    * the files only Scala 2 modules hold.
    */
  def files(
      workspace: Path,
      build: AtomicRef[Maybe[BuildSources]],
      listings: AtomicRef[Map[Path, Chunk[Path]]]
  )(using Frame): Chunk[Path] < (Async & Abort[GitFailed]) =
    GitFiles
      .list(workspace)
      .map: listed =>
        build.get.map:
          case Absent           => listed
          case Present(sources) =>
            generated(workspace, sources, listings).map: added =>
              (listed ++ added).distinct.filterNot(file => sources.scala2Only(workspace / file))

  /** Replaces `build` with the client's; keeps the previous one when sbt can't answer. */
  def refresh(workspace: Path, client: BspClient, build: AtomicRef[Maybe[BuildSources]])(using Frame): Unit < Async =
    Abort.recover[BspTool.Failure](failure =>
      Log.warn(s"Could not read the module sources of $workspace: ${BspTool.message(failure)}")
    ):
      for
        modules <- client.modules.map(_.filterNot(_.isSbtBuild))
        items <- client.sources(modules.map(_.id))
        scala2 = modules.filter(_.scalaVersion.startsWith("2.")).map(_.id).toSet
        (scala2Items, scala3Items) = items.partition(item => scala2.contains(item.module))
        _ <- build.set(Present(BuildSources(scala3Items.flatMap(_.entries), scala2Items.flatMap(_.entries))))
      yield ()

  private def generated(workspace: Path, sources: BuildSources, listings: AtomicRef[Map[Path, Chunk[Path]]])(using
      Frame
  ): Chunk[Path] < Async =
    Kyo
      .foreach(sources.scala3.filter(_.generated)): entry =>
        if entry.isDirectory then filesUnder(entry.path, listings) else Chunk(entry.path)
      .map(_.flatten.flatMap(relativeTo(workspace)))

  private def filesUnder(folder: Path, listings: AtomicRef[Map[Path, Chunk[Path]]])(using Frame): Chunk[Path] < Async =
    Abort.recover[FileSystemException] {
      // sbt lists generated folders it hasn't created.
      case _: FileNotFoundException => Chunk.empty[Path]
      // The last listing keeps the folder's files in the index.
      case error =>
        Log
          .warn(s"Could not list $folder: ${error.getMessage}")
          .andThen(listings.get.map(_.getOrElse(folder, Chunk.empty[Path])))
    }(
      Path
        .runReadOnly(regularFilesUnder(folder))
        .map(files => listings.updateAndGet(_.updated(folder, files)).andThen(files))
    )

  // Scala Native's `walk` skips folders it cannot list; `list` reports them.
  private def regularFilesUnder(folder: Path)(using Frame): Chunk[Path] < PathRead =
    folder.list
      .map: entries =>
        Kyo.foreach(entries): entry =>
          entry.isSymbolicLink.map: link =>
            entry.isDirectory.map: directory =>
              if directory && !link then regularFilesUnder(entry)
              else entry.isRegularFile.map(file => if file then Chunk(entry) else Chunk.empty)
      .map(_.flatten)

  // Definitions hold paths relative to the workspace, so a folder outside it is left out.
  private def relativeTo(workspace: Path)(file: Path): Maybe[Path] =
    if file.parts.startsWith(workspace.parts) then Present(Path(file.parts.drop(workspace.parts.size)*)) else Absent
end BuildSources
