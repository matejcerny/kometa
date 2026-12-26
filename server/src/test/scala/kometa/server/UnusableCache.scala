package kometa.server

import kometa.TestRepository
import kometa.server.domain.{ SbtStart, Workspace }
import kyo.*

/** A cache folder whose dependency DB isn't a database. */
object UnusableCache:
  def init(using Frame): Path < (Sync & Scope & Abort[FileSystemException]) =
    for
      cache <- Path.run(Path.tempDir("kometa-cache"))
      _ <- Path.run(DependencyIndex.database(cache).write("not a database"))
    yield cache

  /** The note `dependencies`, opened on an unusable cache, gives in place of dependency results. */
  def message(dependencies: DependencyIndex)(using Frame): String < Async =
    dependencies.search(Chunk.empty, query = "", kinds = Set.empty, limit = 1).map(_.notes.mkString("\n"))

  /** The workspace of a git repository holding `files`, each a path and its text, with `dependencies`. */
  def workspace(cache: Path, dependencies: DependencyIndex, files: (String, String)*)(using
      Frame
  ): Workspace < (Async & Scope & Abort[FileSystemException | CommandException | Process.ExitCode]) =
    for
      repository <- TestRepository.gitRepository.map(path => Path.runReadOnly(path.realPath))
      _ <- Kyo.foreachDiscard(files)((file, text) => TestRepository.write(repository, file, text))
      workspaces <- Workspaces.init(
        Chunk(repository),
        dependencies,
        cache,
        SbtStart.OnFirstCall,
        start = _ => Kyo.unit,
        shutdown = _ => Kyo.unit
      )
    yield workspaces.all.head
end UnusableCache
