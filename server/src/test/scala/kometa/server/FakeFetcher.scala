package kometa.server

import kometa.domain.SourcesJar
import kometa.server.domain.{ Coordinates, FetchFailed }
import kyo.*

/** Answers every artifact's sources jar with `sources`, and its jars with what `binaries` gives its coordinates. */
final class FakeFetcher(
    sources: Result[FetchFailed, Maybe[SourcesJar]],
    binaries: Coordinates => Result[FetchFailed, Chunk[Path]] = _ =>
      Result.fail(FetchFailed("FakeFetcher has no jars."))
) extends ArtifactFetcher:
  def sourcesJar(coordinates: Coordinates)(using Frame): Maybe[SourcesJar] < (Async & Abort[FetchFailed]) =
    Abort.get(sources)

  def jars(coordinates: Coordinates)(using Frame): Chunk[Path] < (Async & Abort[FetchFailed]) =
    Abort.get(binaries(coordinates))
