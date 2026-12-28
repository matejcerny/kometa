package kometa.server

import kometa.server.domain.FetchFailed
import kyo.*

/** Answers a prefix's completions with what `completions` gives it. */
final class FakeFinder(
    completions: String => Result[FetchFailed, Chunk[String]] = _ => Result.succeed(Chunk.empty)
) extends ArtifactFinder:
  def complete(prefix: String)(using Frame): Chunk[String] < (Async & Abort[FetchFailed]) =
    Abort.get(completions(prefix))
