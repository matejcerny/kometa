package kometa

import kometa.SymbolIndex.*
import kyo.*
import kyo.Path.PathStat

/** A file whose last read or parse failed. Its previous definitions stay in the index. */
final case class FailedFile(path: Path, error: ParseError) derives CanEqual

final case class IndexSnapshot(definitions: Chunk[Definition], failedFiles: Chunk[FailedFile]) derives CanEqual

/** The workspace's definitions, kept in memory. A file is re-parsed when its modified time or size changes. */
final class SymbolIndex private (
    workspace: Path,
    languages: Chunk[LanguageModule],
    files: Chunk[Path] < (Async & Abort[GitFailed]),
    entries: AtomicRef[Map[Path, Entry]],
    warmUp: Fiber[Any, Abort[GitFailed]]
):

  /** Waits for the indexing started by `init`, then re-parses changed files. */
  def refresh(using Frame): IndexSnapshot < (Async & Abort[GitFailed]) =
    for
      _ <- warmUp.getResult
      listed <- files
      previous <- entries.get
      sources = listed.flatMap(path => languages.find(_.handles(path)).map((path, _)))
      updated <- Async.foreach(sources)((path, language) => update(path, language, previous.get(path)))
      current = updated.flatten
      // A concurrent refresh may overwrite newer entries; the next refresh corrects them.
      _ <- entries.set(current.toMap)
    yield IndexSnapshot(
      definitions = current.flatMap((_, entry) => entry.definitions),
      failedFiles = current.collect:
        case (path, Entry.Failed(_, _, error))  => FailedFile(path, error)
        case (path, Entry.Unreadable(_, error)) => FailedFile(path, error)
    )

  private def update(path: Path, language: LanguageModule, previous: Option[Entry])(using
      Frame
  ): Maybe[(Path, Entry)] < Sync =
    val file = workspace / path
    val lastGood = previous.fold(Chunk.empty[Definition])(_.definitions)
    Abort.recover[FileSystemException](error =>
      error match
        // git still lists tracked files deleted from disk.
        case _: FileNotFoundException => Absent
        case _                        => Present((path, Entry.Unreadable(lastGood, ParseError(error.getMessage))))
    )(
      Path
        .runReadOnly(file.stat)
        .map: stamp =>
          previous match
            case Some(entry @ (Entry.Parsed(`stamp`, _) | Entry.Failed(`stamp`, _, _))) => Present((path, entry))
            case _ => parse(file, path, language, stamp, lastGood).map(entry => Present((path, entry)))
    )
  end update

  private def parse(file: Path, path: Path, language: LanguageModule, stamp: PathStat, lastGood: Chunk[Definition])(
      using Frame
  ): Entry < (Sync & Abort[FileSystemException]) =
    Path
      .runReadOnly(file.read)
      .map: text =>
        Abort.recover[ParseError](Entry.Failed(stamp, lastGood, _))(
          language.outline(path, text).map(Entry.Parsed(stamp, _))
        )
end SymbolIndex

object SymbolIndex:
  private enum Entry:
    case Parsed(stamp: PathStat, definitions: Chunk[Definition])

    /** `definitions` are from the last successful parse. */
    case Failed(stamp: PathStat, definitions: Chunk[Definition], error: ParseError)

    /** Has no stamp, so the next refresh retries it. */
    case Unreadable(definitions: Chunk[Definition], error: ParseError)

    def definitions: Chunk[Definition]

  /** Starts indexing in the background. `languages` are tried in order; the first that handles a file parses it.
    * `files` lists the files to index, relative to `workspace`, on every refresh.
    */
  def init(workspace: Path, languages: Chunk[LanguageModule], files: Chunk[Path] < (Async & Abort[GitFailed]))(using
      Frame
  ): SymbolIndex < (Sync & Scope) =
    for
      entries <- AtomicRef.init(Map.empty[Path, Entry])
      // Shares `entries` with the returned index.
      warmUp <- Fiber.init(SymbolIndex(workspace, languages, files, entries, Fiber.unit).refresh)
      // A waiter's interrupt would otherwise stop the indexing.
      waitable <- warmUp.uninterruptible
    yield SymbolIndex(workspace, languages, files, entries, waitable)
end SymbolIndex
