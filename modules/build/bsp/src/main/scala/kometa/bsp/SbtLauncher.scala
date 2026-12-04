package kometa.bsp

import kyo.*

/** Starts and stops the workspace's sbt server with the `sbt` runner. */
object SbtLauncher:
  private val sbtVersion = """(?m)^\s*sbt\.version\s*=\s*(\d+)\.(\d+)""".r

  /** Starts the workspace's sbt server unless one is running. A build that fails to load fails with sbt's output. */
  def start(workspace: Path)(using Frame): Unit < (Async & Abort[ConnectionFailed]) =
    checkVersion(workspace).andThen(bootServer(workspace))

  /** Stops the workspace's sbt server, if one is running. */
  def shutdown(workspace: Path)(using Frame): Unit < (Async & Abort[ConnectionFailed]) =
    runSbt(workspace, Chunk("sbt", "--client", "shutdown"))

  /** `sbt -bsp` feeds our frames to a booting server's load-failure prompt, so the server must be up first. */
  private def bootServer(workspace: Path)(using Frame): Unit < (Async & Abort[ConnectionFailed]) =
    Abort.recover[ConnectionFailed](clientFailure =>
      // The thin client can exit before relaying the load error; batch sbt prints it.
      runSbt(workspace, Chunk("sbt", "about")).andThen(Abort.fail(clientFailure))
    )(runSbt(workspace, Chunk("sbt", "--client", "about")))

  private[bsp] def runSbt(workspace: Path, argv: Chunk[String])(using
      Frame
  ): Unit < (Async & Abort[ConnectionFailed]) =
    for
      // Empty stdin: sbt must not read Kometa's stdin, the MCP channel.
      (output, exitCode) <- launchFailed(argv)(
        Command(argv*).cwd(workspace).stdin("").redirectErrorStream(true).textWithExitCode
      )
      _ <-
        if exitCode.isSuccess then Kyo.unit
        else Abort.fail(exitFailed(argv, exitCode, output))
    yield ()

  private[bsp] def checkVersion(workspace: Path)(using Frame): Unit < (Sync & Abort[ConnectionFailed]) =
    val properties = workspace / "project" / "build.properties"
    readFile(properties.exists).map: exists =>
      if !exists then Kyo.unit
      else
        readFile(properties.read).map: text =>
          sbtVersion.findFirstMatchIn(text) match
            case Some(version) if supportsBsp(version.group(1).toInt, version.group(2).toInt) => Kyo.unit
            case Some(version)                                                                =>
              Abort.fail(ConnectionFailed(s"sbt ${version.group(1)}.${version.group(2)} has no BSP; use sbt 1.4+"))
            case None => Kyo.unit

  private def supportsBsp(major: Int, minor: Int): Boolean = major > 1 || (major == 1 && minor >= 4)

  private[bsp] def exitFailed(argv: Chunk[String], exitCode: Process.ExitCode, output: String): ConnectionFailed =
    ConnectionFailed(s"`${argv.mkString(" ")}` failed with exit code ${exitCode.toInt}:\n$output")

  private[bsp] def readFile[A](program: A < PathRead)(using Frame): A < (Sync & Abort[ConnectionFailed]) =
    Abort.recover[FileSystemException](error => Abort.fail(ConnectionFailed(error.getMessage)))(
      Path.runReadOnly(program)
    )

  private[bsp] def launchFailed[A, S](argv: Chunk[String])(program: A < (S & Abort[CommandException]))(using
      Frame
  ): A < (S & Abort[ConnectionFailed]) =
    Abort.recover[CommandException](error =>
      Abort.fail(ConnectionFailed(s"Could not run `${argv.mkString(" ")}`: ${error.getMessage}"))
    )(program)
end SbtLauncher
