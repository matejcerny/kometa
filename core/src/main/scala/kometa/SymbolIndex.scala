package kometa

import kometa.SymbolIndex.*
import kyo.*
import kyo.Path.PathStat

/** A file whose last parse failed. Its previous definitions stay in the index. */
final case class FailedFile(path: Path, error: ParseError) derives CanEqual

final case class IndexSnapshot(definitions: Chunk[Definition], failedFiles: Chunk[FailedFile]) derives CanEqual

/** The workspace's definitions, kept in memory. A file is re-parsed when its modified time or size changes. */
final class SymbolIndex private (
    workspace: Path,
    languages: Chunk[LanguageModule],
    entries: AtomicRef[Map[Path, Entry]]
):

  def refresh(using Frame): IndexSnapshot < (Async & Abort[GitFailed]) =
    for
      files <- GitFiles.list(workspace)
      previous <- entries.get
      sources = files.flatMap(path => languages.find(_.handles(path)).map((path, _)))
      updated <- Async.foreach(sources)((path, language) => update(path, language, previous.get(path)))
      current = updated.flatten
      // A concurrent refresh may overwrite newer entries; the next refresh corrects them.
      _ <- entries.set(current.toMap)
    yield IndexSnapshot(
      definitions = current.flatMap((_, entry) => entry.definitions),
      failedFiles = current.collect:
        case (path, Entry.Failed(_, _, error)) => FailedFile(path, error)
    )

  private def update(path: Path, language: LanguageModule, previous: Option[Entry])(using
      Frame
  ): Maybe[(Path, Entry)] < Sync =
    val file = workspace / path
    // git still lists tracked files deleted from disk.
    Abort.recover[FileSystemException](_ => Absent)(
      Path
        .runReadOnly(file.stat)
        .map: stamp =>
          previous match
            case Some(entry) if entry.stamp == stamp => Present((path, entry))
            case _ => parse(file, path, language, stamp, previous).map(entry => Present((path, entry)))
    )

  private def parse(file: Path, path: Path, language: LanguageModule, stamp: PathStat, previous: Option[Entry])(using
      Frame
  ): Entry < Sync =
    val lastGood = previous.fold(Chunk.empty[Definition])(_.definitions)
    Abort.recover[ParseError](Entry.Failed(stamp, lastGood, _))(
      for
        text <- Abort.recover[FileSystemException](error => Abort.fail(ParseError(error.getMessage)))(
          Path.runReadOnly(file.read)
        )
        definitions <- language.outline(path, text)
      yield Entry.Parsed(stamp, definitions)
    )
end SymbolIndex

object SymbolIndex:
  private enum Entry:
    case Parsed(stamp: PathStat, definitions: Chunk[Definition])

    /** `definitions` are from the last successful parse. */
    case Failed(stamp: PathStat, definitions: Chunk[Definition], error: ParseError)

    def stamp: PathStat
    def definitions: Chunk[Definition]

  /** `languages` are tried in order; the first that handles a file parses it. */
  def init(workspace: Path, languages: Chunk[LanguageModule])(using Frame): SymbolIndex < Sync =
    AtomicRef.init(Map.empty[Path, Entry]).map(SymbolIndex(workspace, languages, _))
