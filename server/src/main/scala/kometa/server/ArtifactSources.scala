package kometa.server

import kometa.domain.Definition
import kometa.server.domain.{ Coordinates, FetchFailed }
import kyo.*

/** A published artifact's sources jar, looked up without sbt or workspaces. */
private[server] object ArtifactSources:
  /** The definitions in `artifact`'s sources jar, kept indexed for the session, or the error to answer. `combined`
    * names the inputs given with `artifact`; any is an error.
    */
  def definitions(
      artifact: String,
      combined: Chunk[String],
      fetcher: ArtifactFetcher,
      dependencies: DependencyIndex
  )(using Frame): Either[String, Chunk[Definition]] < Async =
    fetched(artifact, combined)(sources(_, fetcher, dependencies))

  /** The definitions as `definitions` gives them, with the artifact's jar and its dependencies' jars. */
  def withJars(
      artifact: String,
      combined: Chunk[String],
      fetcher: ArtifactFetcher,
      dependencies: DependencyIndex
  )(using Frame): Either[String, (Chunk[Definition], Chunk[Path])] < Async =
    fetched(artifact, combined): coordinates =>
      Async
        .zip(sources(coordinates, fetcher, dependencies), fetcher.jars(coordinates))
        .map((found, jars) => found.map((_, jars)))

  /** What `fetch` answers for `artifact`'s coordinates, or the error to answer. */
  private def fetched[A](artifact: String, combined: Chunk[String])(
      fetch: Coordinates => Either[String, A] < (Async & Abort[FetchFailed])
  )(using Frame): Either[String, A] < Async =
    if combined.nonEmpty then Left(s"artifact can't be combined with ${combined.mkString(" or ")}.")
    else
      Coordinates.parse(artifact) match
        case Left(problem)      => Left(problem)
        case Right(coordinates) => Abort.recover[FetchFailed](failed => Left(failed.message))(fetch(coordinates))

  private def sources(coordinates: Coordinates, fetcher: ArtifactFetcher, dependencies: DependencyIndex)(using
      Frame
  ): Either[String, Chunk[Definition]] < (Async & Abort[FetchFailed]) =
    fetcher
      .sourcesJar(coordinates)
      .map:
        case Present(jar) => dependencies.keep(jar).map(Right(_))
        case Absent       => Left(s"No sources jar is published for ${coordinates.value}.")
end ArtifactSources
