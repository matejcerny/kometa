package kometa.server

import kometa.domain.{ BuildFailure, GitFailed, ScalaSources }
import kometa.scala3.Scala3Language
import kometa.{ GitFiles, LanguageModule }
import kyo.*

private[server] object BuildSources:

  /** The Scala files to index, relative to `workspace`, with their languages: git's as Scala 3 until `build` loads;
    * then also the generated sources, each with `build`'s language.
    */
  def files(
      workspace: Path,
      build: AtomicRef[Maybe[domain.BuildSources]],
      listings: AtomicRef[Map[Path, Chunk[Path]]]
  )(using Frame): Chunk[(Path, LanguageModule)] < (Async & Abort[GitFailed]) =
    GitFiles
      .list(workspace)
      .map: listed =>
        build.get.map:
          case Absent           => listed.map((_, Scala3Language))
          case Present(sources) =>
            generated(workspace, sources, listings).map: added =>
              (listed ++ added).distinct.flatMap(file => sources.language(workspace / file).map((file, _)).toChunk)
      .map(_.filter((file, language) => language.handles(file)))

  /** Replaces `build` with the build's `sources` and passes them to `stored`, or keeps the previous one when sbt can't
    * answer. True if replaced.
    */
  def refresh(
      workspace: Path,
      sources: Chunk[ScalaSources] < (Async & Abort[BuildFailure]),
      build: AtomicRef[Maybe[domain.BuildSources]],
      stored: Chunk[ScalaSources] => Unit < Sync
  )(using Frame): Boolean < Async =
    Abort.recover[BuildFailure](failure =>
      Log.warn(s"Could not read the module sources of $workspace: ${failure.message}").andThen(false)
    ):
      sources.map(modules => build.set(Present(domain.BuildSources(modules))).andThen(stored(modules)).andThen(true))

  private def generated(workspace: Path, sources: domain.BuildSources, listings: AtomicRef[Map[Path, Chunk[Path]]])(
      using Frame
  ): Chunk[Path] < Async =
    Kyo
      .foreach(sources.generated): entry =>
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
