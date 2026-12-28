package kometa.server

import java.nio.charset.StandardCharsets.UTF_8
import kometa.server.domain.FetchFailed
import kyo.*

/** Runs Coursier's `cs` command-line tool. */
private[server] object CoursierCommand:
  /** The non-empty lines `program`'s `command` prints, or its first error line when it fails. */
  def run(program: String, command: String, arguments: String*)(using
      Frame
  ): Chunk[String] < (Async & Abort[FetchFailed]) =
    val argv = Chunk(program, command) ++ arguments
    Abort.recover[CommandException](error => Abort.fail(FetchFailed(notRun(program, error))))(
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
              FetchFailed(lines(stderr).headMaybe.getOrElse(s"`cs $command` failed with exit code ${exitCode.toInt}."))
            )
          )
        yield printed
    )
  end run

  private def notRun(program: String, error: CommandException): String =
    error match
      case _: ProgramNotFoundException =>
        s"Couldn't find `$program`. Install Coursier and put `cs` on PATH: https://get-coursier.io/docs/cli-installation"
      case _ => s"Couldn't run `$program`: ${error.getMessage}"

  private def lines(bytes: Chunk[Byte]): Chunk[String] =
    Chunk.from(String(bytes.toArray, UTF_8).linesIterator.filter(_.nonEmpty).toSeq)
end CoursierCommand
