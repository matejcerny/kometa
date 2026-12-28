package kometa.server

import kometa.domain.SourcesJar
import kometa.sbt.SourcesJarPath
import kometa.server.domain.{ Coordinates, FetchFailed }
import kyo.*

/** Downloads a published artifact's jars. */
private[server] trait ArtifactFetcher:
  /** The artifact's sources jar, Absent when none is published. */
  def sourcesJar(coordinates: Coordinates)(using Frame): Maybe[SourcesJar] < (Async & Abort[FetchFailed])

  /** The artifact's jar and its dependencies' jars. */
  def jars(coordinates: Coordinates)(using Frame): Chunk[Path] < (Async & Abort[FetchFailed])

private[server] object ArtifactFetcher:
  /** Runs `program`, Coursier's `cs` command-line tool. */
  def coursier(program: String): ArtifactFetcher = Coursier(program)

  final private class Coursier(program: String) extends ArtifactFetcher:
    def sourcesJar(coordinates: Coordinates)(using Frame): Maybe[SourcesJar] < (Async & Abort[FetchFailed]) =
      fetch("--sources", "--intransitive", coordinates.value).map(_.headMaybe.map(SourcesJarPath.parse))

    def jars(coordinates: Coordinates)(using Frame): Chunk[Path] < (Async & Abort[FetchFailed]) =
      fetch(coordinates.value)

    /** The paths `cs fetch` prints. */
    private def fetch(arguments: String*)(using Frame): Chunk[Path] < (Async & Abort[FetchFailed]) =
      CoursierCommand.run(program, "fetch", "-q" +: arguments*).map(_.map(Path(_)))
