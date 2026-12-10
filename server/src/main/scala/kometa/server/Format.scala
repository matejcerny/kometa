package kometa.server

import kometa.domain.{ BuildFailure, FormatStatus, Formatted }
import kometa.server.domain.{ FormatInput as Input, FormatTarget, FormattedFiles, Workspace, WorkspaceName }
import kyo.*
import kyo.McpHandler.ToolOutcome

/** `format`. */
private[server] object Format:

  def handler(workspaces: Workspaces)(using Frame): McpHandler[Input, ToolOutcome, Nothing] =
    McpHandler.toolRaw[Input](
      name = "format",
      description = "Formats files with the build's sbt-scalafmt, in one sbt run per innermost workspace holding " +
        "them (scope files), or a workspace's root project, the projects it aggregates and the sbt build files " +
        "(scope all). Lists the files it changed: re-read them before editing. Files .scalafmt.conf excludes stay " +
        "as they are. " +
        s"${Compile.startsSbt}\n${workspaces.listing}",
      annotations = Compile.annotations
    ): input =>
      target(input) match
        case Left(problem)                    => ToolOutcome.error(problem)
        case Right(FormatTarget.Files(paths)) => formatFiles(workspaces, paths)
        case Right(FormatTarget.All(name))    =>
          BuildTool.withBuild(workspaces, name): (workspace, progress) =>
            progress
              .update(s"Formatting ${workspace.name}")
              .andThen(workspace.formatting.formatAll(progress.update(_)))
              .map: formatted =>
                val lines = problems(workspace.name, formatted)
                ToolOutcome.ok(McpContent.Text(if lines.isEmpty then "Formatted." else lines.mkString("\n")))

  /** The input checked for the fields its scope needs, and only those. */
  def target(input: Input): Either[String, FormatTarget] =
    input.scope match
      case "files" =>
        for
          _ <- Either.cond(input.paths.nonEmpty, (), "Scope files needs paths.")
          _ <- Either.cond(input.workspace.isEmpty, (), "Scope files takes no workspace.")
        yield FormatTarget.Files(input.paths)
      case "all" =>
        for
          workspace <- input.workspace.toOption.toRight("Scope all needs workspace.")
          _ <- Either.cond(input.paths.isEmpty, (), "Scope all takes no paths.")
        yield FormatTarget.All(workspace)
      case other => Left(s"Unknown scope: $other. Known: files, all.")

  /** The files that changed, then what went wrong in each workspace; an error when no workspace's format ran. */
  def filesReply(runs: Chunk[FormattedFiles]): ToolOutcome =
    val changed = runs.flatMap(_.changed)
    val failures = runs.flatMap: run =>
      run.outcome.fold(
        failure => Chunk(s"Could not format in ${run.workspace}: ${failure.message}"),
        problems(run.workspace, _)
      )
    val listed =
      if changed.nonEmpty then
        s"Changed ${Compile.counted(changed.size, "file")}; re-read before editing:" +: changed.map(_.toString)
      else if failures.isEmpty then Chunk("Already formatted.")
      else Chunk.empty
    val text = (listed ++ failures).mkString("\n")
    if runs.forall(_.outcome.isLeft) then ToolOutcome.error(text) else ToolOutcome.ok(McpContent.Text(text))

  /** Missing files and files outside every workspace fail before sbt runs. */
  private def formatFiles(workspaces: Workspaces, paths: Chunk[String])(using Frame): ToolOutcome < Async =
    Kyo
      .foreach(paths)(BuildTool.realPath)
      .map: resolved =>
        val missing = resolved.collect { case Left(problem) => problem }
        val placed =
          resolved.collect { case Right(file) => file }.distinct.map(file => file -> workspaces.containing(file))
        val outside = placed.collect { case (file, Absent) => s"$file is outside every workspace." }
        if missing.nonEmpty then ToolOutcome.error(missing.mkString("\n"))
        else if outside.nonEmpty then ToolOutcome.error((outside :+ workspaces.listing).mkString(" "))
        else
          val batches = workspaces.all
            .map(workspace =>
              workspace -> placed.collect { case (file, Present(owner)) if owner.name == workspace.name => file }
            )
            .filter((_, files) => files.nonEmpty)
          Progress.run("Formatting"): progress =>
            Kyo.foreach(batches)((workspace, files) => formatIn(workspace, files, progress)).map(filesReply)

  private def formatIn(workspace: Workspace, files: Chunk[Path], progress: Progress)(using
      Frame
  ): FormattedFiles < Async =
    for
      before <- modifiedTimes(files)
      _ <- progress.update(s"Formatting ${Compile.counted(files.size, "file")} in ${workspace.name}")
      outcome <- Abort.recover[BuildFailure](failure => Left(failure))(
        workspace.formatting.format(files, progress.update(_)).map(Right(_))
      )
      after <- modifiedTimes(files)
    yield
      val changed = files.zip(before.zip(after)).collect { case (file, (was, now)) if was != now => file }
      FormattedFiles(workspace.name, outcome, changed)

  /** Absent for a file Kometa can't read the time of. */
  private def modifiedTimes(files: Chunk[Path])(using Frame): Chunk[Maybe[Long]] < Sync =
    Kyo.foreach(files): file =>
      Abort.recover[FileSystemException](_ => Absent)(
        Path.runReadOnly(file.stat).map(stat => Present(stat.lastModifiedMs))
      )

  /** sbt's failure and the errors it logged; empty when it formatted cleanly. */
  private def problems(workspace: WorkspaceName, formatted: Formatted): Chunk[String] =
    val status = formatted.status match
      case FormatStatus.Finished        => Chunk.empty
      case FormatStatus.Failed(message) => Chunk(s"Formatting failed in $workspace: $message")
      case FormatStatus.PluginMissing   =>
        Chunk(
          s"$workspace lacks sbt-scalafmt: add " +
            """addSbtPlugin("org.scalameta" % "sbt-scalafmt" % ...) to project/plugins.sbt."""
        )
    status ++ formatted.loggedErrors.map(error => s"error: $error")
end Format
