package kometa.server

import kometa.domain.{ Definition, SourcesJar }
import kometa.server.domain.{ Coordinates, FetchFailed }
import kyo.*

/** A published artifact's sources jar, looked up without sbt or workspaces. */
private[server] object ArtifactSources:
  /** The definitions in `artifact`'s sources jar, kept in memory among recent lookups, or the error to answer.
    * `combined` names the inputs given with `artifact`; any is an error.
    */
  def definitions(
      artifact: String,
      combined: Chunk[String],
      fetcher: ArtifactFetcher,
      dependencies: DependencyIndex
  )(using Frame): Either[String, Chunk[Definition]] < Async =
    fetched(artifact, combined)(sources(_, fetcher, dependencies).map(_.map(_._1)))

  /** `artifact`'s sources jar, unindexed, or the error to answer as `definitions` does. */
  def sourcesJar(artifact: String, combined: Chunk[String], fetcher: ArtifactFetcher)(using
      Frame
  ): Either[String, SourcesJar] < Async =
    fetched(artifact, combined)(published(_, fetcher))

  /** The definitions as `definitions` gives them, with `artifact`'s coordinates at their sources jar's version. */
  def pinned(
      artifact: String,
      combined: Chunk[String],
      fetcher: ArtifactFetcher,
      dependencies: DependencyIndex
  )(using Frame): Either[String, (Chunk[Definition], Coordinates)] < Async =
    fetched(artifact, combined)(sources(_, fetcher, dependencies))

  /** What `fetch` answers for `artifact`'s coordinates, or the error to answer. */
  private def fetched[A](artifact: String, combined: Chunk[String])(
      fetch: Coordinates => Either[String, A] < (Async & Abort[FetchFailed])
  )(using Frame): Either[String, A] < Async =
    if combined.nonEmpty then Left(s"artifact can't be combined with ${combined.mkString(" or ")}.")
    else
      Coordinates.parse(artifact) match
        case Left(problem)      => Left(problem)
        case Right(coordinates) => Abort.recover[FetchFailed](failed => Left(failed.message))(fetch(coordinates))

  /** The sources jar's definitions, and `coordinates` at its version when its path gives one. */
  private def sources(coordinates: Coordinates, fetcher: ArtifactFetcher, dependencies: DependencyIndex)(using
      Frame
  ): Either[String, (Chunk[Definition], Coordinates)] < (Async & Abort[FetchFailed]) =
    published(coordinates, fetcher).map:
      case Right(jar) =>
        dependencies
          .keep(jar)
          .map(found => Right((found, jar.version.fold(coordinates)(version => coordinates.at(version.value)))))
      case Left(problem) => Left(problem)

  private def published(coordinates: Coordinates, fetcher: ArtifactFetcher)(using
      Frame
  ): Either[String, SourcesJar] < (Async & Abort[FetchFailed]) =
    fetcher.sourcesJar(coordinates).map(_.toRight(s"No sources jar is published for ${coordinates.value}."))
end ArtifactSources
