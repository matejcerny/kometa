package kometa.sbt

import kyo.*

/** sbt could not be reached, or its build failed to load. */
final case class ConnectionFailed(message: String) derives CanEqual

/** Starts and stops the workspace's sbt server with the `sbt` runner. */
object SbtLauncher:

  /** Starts the workspace's sbt server unless one is running. A build that fails to load fails with sbt's output. */
  def start(workspace: Path)(using Frame): Unit < (Async & Abort[ConnectionFailed]) =
    Abort.recover[ConnectionFailed](clientFailure =>
      // The thin client can exit before relaying the load error; batch sbt prints it.
      runSbt(workspace, Chunk("sbt", "about")).andThen(Abort.fail(clientFailure))
    )(runSbt(workspace, Chunk("sbt", "--client", "about")))

  /** Stops the workspace's sbt server, if one is running. */
  def shutdown(workspace: Path)(using Frame): Unit < (Async & Abort[ConnectionFailed]) =
    runSbt(workspace, Chunk("sbt", "--client", "shutdown"))

  private def runSbt(workspace: Path, argv: Chunk[String])(using Frame): Unit < (Async & Abort[ConnectionFailed]) =
    val command = argv.mkString(" ")
    for
      // Empty stdin: sbt must not read Kometa's stdin, the MCP channel.
      (output, exitCode) <- Abort.recover[CommandException](error =>
        Abort.fail(ConnectionFailed(s"Could not run `$command`: ${error.getMessage}"))
      )(Command(argv*).cwd(workspace).stdin("").redirectErrorStream(true).textWithExitCode)
      _ <-
        if exitCode.isSuccess then Kyo.unit
        else Abort.fail(ConnectionFailed(s"`$command` failed with exit code ${exitCode.toInt}:\n$output"))
    yield ()
    end for
  end runSbt
end SbtLauncher
