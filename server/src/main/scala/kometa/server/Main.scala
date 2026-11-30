package kometa.server

import kometa.GitFailed
import kometa.GitFiles
import kometa.bsp.SbtConnector
import kyo.*

final case class UsageError(message: String) derives CanEqual

/** One line per problem, across every workspace given. */
final case class BadWorkspaces(problems: Chunk[String]) derives CanEqual

object Main extends KyoApp:
  run:
    for
      valid <- workspaces(args)
      logFolder <- FileLog.folder
      _ <- KometaServer.serve(valid, SbtConnector.connect, SbtConnector.shutdown, logFolder)
    yield ()

  /** Real paths of the `--workspace` folders in argument order, or the current folder without arguments. */
  private[server] def workspaces(arguments: Chunk[String])(using
      Frame
  ): Chunk[Path] < (Async & Abort[UsageError | BadWorkspaces]) =
    for
      folders <- if arguments.isEmpty then Path.cwd.map(Chunk(_)) else Abort.get(parse(arguments.toList))
      resolved <- Kyo.foreach(folders)(resolve)
      found = resolved.collect { case Right(workspace) => workspace }
      problems = resolved.collect { case Left(problem) => problem } ++ duplicates(found)
      valid <- Abort.get(Either.cond(problems.isEmpty, found, BadWorkspaces(problems)))
    yield valid

  private def parse(arguments: List[String]): Either[UsageError, Chunk[Path]] =
    arguments match
      case Nil                             => Right(Chunk.empty)
      case "--workspace" :: folder :: rest => parse(rest).map(Path(folder) +: _)
      case _                               => Left(UsageError("Usage: kometa [--workspace <dir>]..."))

  // Left is what is wrong with the folder.
  private def resolve(folder: Path)(using Frame): Either[String, Path] < Async =
    Abort.recover[FileSystemException](error =>
      error match
        case _: FileNotFoundException => Left(s"$folder: no such folder")
        case _                        => Left(s"$folder: ${error.getMessage}")
    ):
      Path
        .runReadOnly(folder.realPath)
        .map: workspace =>
          Abort.recover[GitFailed](failed => Left(failed.message)):
            GitFiles.list(workspace).andThen(Right(workspace))

  private def duplicates(workspaces: Chunk[Path]): Chunk[String] =
    val distinct = workspaces.distinct
    val repeated =
      distinct.filter(workspace => workspaces.count(_ == workspace) > 1).map(path => s"$path: given more than once")
    val sameName = distinct
      .map(_.name)
      .distinct
      .flatMap: name =>
        val named = distinct.filter(_.name == name)
        if named.size > 1 then Chunk(s"Same folder name: ${named.mkString(", ")}") else Chunk.empty
    repeated ++ sameName
end Main
