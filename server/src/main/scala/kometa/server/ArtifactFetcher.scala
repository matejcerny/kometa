package kometa.server

import java.nio.charset.StandardCharsets.UTF_8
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
      val argv = Chunk(program, "fetch", "-q") ++ arguments
      Abort.recover[CommandException](error => Abort.fail(FetchFailed(notRun(error))))(
        Scope.run:
          for
            // Empty stdin: cs must not read Kometa's stdin, the MCP channel.
            process <- Command(argv*).stdin("").spawn
            (stdout, stderr) <- Async.zip(Scope.run(process.stdout.run), Scope.run(process.stderr.run))
            exitCode <- process.waitFor
            printed <- Abort.get(
              Either.cond(
                exitCode.isSuccess,
                lines(stdout),
                FetchFailed(lines(stderr).headMaybe.getOrElse(s"`cs fetch` failed with exit code ${exitCode.toInt}."))
              )
            )
          yield printed.map(Path(_))
      )
    end fetch

    private def notRun(error: CommandException): String =
      error match
        case _: ProgramNotFoundException =>
          s"Couldn't find `$program`. Install Coursier and put `cs` on PATH: https://get-coursier.io/docs/cli-installation"
        case _ => s"Couldn't run `$program`: ${error.getMessage}"

    private def lines(bytes: Chunk[Byte]): Chunk[String] =
      Chunk.from(String(bytes.toArray, UTF_8).linesIterator.filter(_.nonEmpty).toSeq)
  end Coursier
end ArtifactFetcher
