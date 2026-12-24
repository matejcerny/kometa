package kometa.server

import kometa.domain.SourcesJar
import kometa.server.domain.{ Coordinates, FetchFailed }
import kyo.*

/** Answers every artifact's sources jar with `sources` and its jars with `binaries`. */
final class FakeFetcher(
    sources: Result[FetchFailed, Maybe[SourcesJar]],
    binaries: Result[FetchFailed, Chunk[Path]] = Result.fail(FetchFailed("FakeFetcher has no jars."))
) extends ArtifactFetcher:
  def sourcesJar(coordinates: Coordinates)(using Frame): Maybe[SourcesJar] < (Async & Abort[FetchFailed]) =
    Abort.get(sources)

  def jars(coordinates: Coordinates)(using Frame): Chunk[Path] < (Async & Abort[FetchFailed]) =
    Abort.get(binaries)
