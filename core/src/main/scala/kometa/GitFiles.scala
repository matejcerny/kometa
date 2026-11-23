package kometa

import java.nio.charset.StandardCharsets.UTF_8
import kyo.*

/** Also covers a workspace outside git. */
final case class GitFailed(message: String) derives CanEqual

object GitFiles:
  /** Tracked and untracked files, minus ignored ones, relative to `workspace`. */
  def list(workspace: Path)(using Frame): Chunk[Path] < (Async & Abort[GitFailed]) =
    val argv = Chunk("git", "ls-files", "-z", "--cached", "--others", "--exclude-standard")
    Abort.recover[CommandException](error => Abort.fail(GitFailed(s"Could not run git: ${error.getMessage}")))(
      Scope.run:
        for
          process <- Command(argv*).cwd(workspace).stdin("").spawn
          // Drains both pipes at once: a full stderr pipe would stall git.
          (stdout, stderr) <- Async.zip(Scope.run(process.stdout.run), Scope.run(process.stderr.run))
          exitCode <- process.waitFor
          files <- Abort.get(
            Either.cond(
              exitCode.isSuccess,
              parse(decode(stdout)),
              GitFailed(s"git ls-files failed in $workspace: ${decode(stderr).trim}")
            )
          )
        yield files
    )
  end list

  private def decode(bytes: Chunk[Byte]): String = String(bytes.toArray, UTF_8)

  // Unmerged files appear once per conflict stage.
  private def parse(output: String): Chunk[Path] =
    Chunk.from(output.split('\u0000')).filter(_.nonEmpty).distinct.map(Path(_))
end GitFiles
