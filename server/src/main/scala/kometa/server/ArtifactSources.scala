package kometa.server

import kometa.domain.{ Definition, SourcesJar }
import kometa.server.domain.{ Coordinates, DependenciesUnavailable, FetchFailed }
import kyo.*

/** A published artifact's sources jar, looked up without sbt or workspaces. */
private[server] object ArtifactSources:
  /** What `DependencyIndex.awaitNamed` finds for `name` in `artifact`'s sources jar, or the error to answer. `combined`
    * names the inputs given with `artifact`; any is an error.
    */
  def named(
      artifact: String,
      combined: Chunk[String],
      fetcher: ArtifactFetcher,
      dependencies: DependencyIndex,
      name: String
  )(using Frame): Either[String, Chunk[Definition]] < Async =
    fetched(artifact, combined): coordinates =>
      published(coordinates, fetcher).map:
        case Right(jar) =>
          Abort.recover[DependenciesUnavailable](problem => Left(problem.message)):
            dependencies.awaitNamed(jar, name).map(Right(_))
        case Left(problem) => Left(problem)

  /** `artifact`'s sources jar, unindexed, or the error to answer. */
  def sourcesJar(artifact: String, combined: Chunk[String], fetcher: ArtifactFetcher)(using
      Frame
  ): Either[String, SourcesJar] < Async =
    fetched(artifact, combined)(published(_, fetcher))

  /** The jar as `sourcesJar` gives it, with `artifact`'s coordinates at its version when its path gives one. */
  def pinned(artifact: String, combined: Chunk[String], fetcher: ArtifactFetcher)(using
      Frame
  ): Either[String, (SourcesJar, Coordinates)] < Async =
    fetched(artifact, combined): coordinates =>
      published(coordinates, fetcher).map(_.map(jar => (jar, at(coordinates, jar))))

  /** What `fetch` answers for `artifact`'s coordinates, or the error to answer. */
  private def fetched[A](artifact: String, combined: Chunk[String])(
      fetch: Coordinates => Either[String, A] < (Async & Abort[FetchFailed])
  )(using Frame): Either[String, A] < Async =
    if combined.nonEmpty then Left(s"artifact can't be combined with ${combined.mkString(" or ")}.")
    else
      Coordinates.parse(artifact) match
        case Left(problem)      => Left(problem)
        case Right(coordinates) => Abort.recover[FetchFailed](failed => Left(failed.message))(fetch(coordinates))

  /** `coordinates` at `jar`'s version when its path gives one. */
  private def at(coordinates: Coordinates, jar: SourcesJar): Coordinates =
    jar.version.fold(coordinates)(version => coordinates.at(version.value))

  private def published(coordinates: Coordinates, fetcher: ArtifactFetcher)(using
      Frame
  ): Either[String, SourcesJar] < (Async & Abort[FetchFailed]) =
    fetcher.sourcesJar(coordinates).map(_.toRight(s"No sources jar is published for ${coordinates.value}."))
end ArtifactSources
