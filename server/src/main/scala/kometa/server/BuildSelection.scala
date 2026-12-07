package kometa.server

import kyo.*

/** Tells which build tool a workspace uses from the files at its root. */
private[server] object BuildSelection:
  private val sbtVersion = """(?m)^\s*sbt\.version\s*=[ \t]*\S""".r
  private val millFiles = Chunk("build.mill", "build.mill.scala", "build.sc")

  /** Left is why Kometa can't build the workspace. */
  def check(workspace: Path)(using Frame): Either[String, Path] < (Sync & Abort[FileSystemException]) =
    for
      hasBuild <- Path.runReadOnly((workspace / "build.sbt").exists)
      pinned <- pinsSbtVersion(workspace)
      mill <- Kyo.foreach(millFiles)(file => Path.runReadOnly((workspace / file).exists)).map(_.contains(true))
    yield (hasBuild || pinned, mill) match
      case (true, false)  => Right(workspace)
      case (false, true)  => Left(s"Detected Mill in $workspace. Kometa currently supports only sbt.")
      case (true, true)   => Left(s"Detected both sbt and Mill in $workspace. Kometa can't tell which one to use.")
      case (false, false) => Left(s"No sbt build in $workspace. Point --workspace at the build root.")

  private def pinsSbtVersion(workspace: Path)(using Frame): Boolean < (Sync & Abort[FileSystemException]) =
    val properties = workspace / "project" / "build.properties"
    Path.runReadOnly:
      properties.exists.map: hasProperties =>
        if hasProperties then properties.read.map(sbtVersion.findFirstIn(_).nonEmpty) else false
end BuildSelection
