package kometa.server

import kometa.GitFailed
import kometa.GitFiles
import kometa.sbt.SbtLauncher
import kyo.*

final case class UsageError(message: String) derives CanEqual

/** One line per problem, across every workspace given. */
final case class BadWorkspaces(problems: Chunk[String]) derives CanEqual

object Main extends KyoApp:
  run:
    for
      current <- Path.cwd
      (valid, sbtStart) <- workspaces(args, current)
      logFolder <- FileLog.folder
      cacheFolder <- DependencyIndex.folder
      _ <- KometaServer.serve(valid, sbtStart, SbtLauncher.start, SbtLauncher.shutdown, logFolder, cacheFolder)
    yield ()

  /** Real paths of the `--workspace` folders in argument order, or `current` without any, and when sbt starts. Each
    * must hold an sbt build at its root.
    */
  private[server] def workspaces(arguments: Chunk[String], current: Path)(using
      Frame
  ): (Chunk[Path], Workspaces.SbtStart) < (Async & Abort[UsageError | BadWorkspaces]) =
    for
      (named, sbtStart) <- Abort.get(parse(arguments.toList))
      folders = if named.isEmpty then Chunk(current) else named
      resolved <- Kyo.foreach(folders)(resolve)
      found = resolved.collect { case Right(workspace) => workspace }
      problems = resolved.collect { case Left(problem) => problem } ++ duplicates(found)
      valid <- Abort.get(Either.cond(problems.isEmpty, found, BadWorkspaces(problems)))
    yield (valid, sbtStart)

  private def parse(arguments: List[String]): Either[UsageError, (Chunk[Path], Workspaces.SbtStart)] =
    arguments match
      case Nil                             => Right((Chunk.empty, Workspaces.SbtStart.AtLaunch))
      case "--workspace" :: folder :: rest =>
        parse(rest).map((folders, sbtStart) => (Path(folder) +: folders, sbtStart))
      case "--lazy-sbt-start" :: rest =>
        parse(rest).map((folders, _) => (folders, Workspaces.SbtStart.OnFirstCall))
      case _ => Left(UsageError("Usage: kometa [--workspace <dir>]... [--lazy-sbt-start]"))

  // Left is what is wrong with the folder.
  private def resolve(folder: Path)(using Frame): Either[String, Path] < Async =
    Abort.recover[FileSystemException](error =>
      error match
        case _: FileNotFoundException => Left(s"$folder: no such folder")
        case _                        => Left(s"$folder: ${error.getMessage}")
    ):
      RealPath
        .of(folder)
        .map: workspace =>
          Abort.recover[GitFailed](failed => Left(failed.message)):
            GitFiles.list(workspace).andThen(BuildSelection.check(workspace))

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
