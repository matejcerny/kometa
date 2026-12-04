package kometa.server

import kyo.*

/** Tells which build tool a workspace uses from the files at its root. */
private[server] object BuildSelection:
  private val sbtVersion = """(?m)^\s*sbt\.version\s*=[ \t]*(\S+)""".r
  private val millFiles = Chunk("build.mill", "build.mill.scala", "build.sc")

  /** Left is why Kometa can't build the workspace. */
  def check(workspace: Path)(using Frame): Either[String, WorkspaceFolder] < (Sync & Abort[FileSystemException]) =
    for
      hasBuild <- Path.runReadOnly((workspace / "build.sbt").exists)
      version <- pinnedVersion(workspace)
      mill <- Kyo.foreach(millFiles)(file => Path.runReadOnly((workspace / file).exists)).map(_.contains(true))
    yield (hasBuild || version.nonEmpty, mill) match
      case (true, false)  => Right(WorkspaceFolder(workspace, version))
      case (false, true)  => Left(s"Detected Mill in $workspace. Kometa currently supports only sbt.")
      case (true, true)   => Left(s"Detected both sbt and Mill in $workspace. Kometa can't tell which one to use.")
      case (false, false) => Left(s"No sbt build in $workspace. Point --workspace at the build root.")

  private def pinnedVersion(workspace: Path)(using Frame): Maybe[String] < (Sync & Abort[FileSystemException]) =
    val properties = workspace / "project" / "build.properties"
    Path.runReadOnly:
      properties.exists.map: hasProperties =>
        if hasProperties then
          properties.read.map(text => Maybe.fromOption(sbtVersion.findFirstMatchIn(text).map(_.group(1))))
        else Absent
end BuildSelection
