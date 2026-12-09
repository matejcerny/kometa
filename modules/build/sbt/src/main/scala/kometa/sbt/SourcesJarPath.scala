package kometa.sbt

import kometa.domain.{ Artifact, FileUri, SourcesJar, Version }
import kyo.*

object SourcesJarPath:
  private val suffix = "-sources.jar"

  /** Reads artifact and version from a Maven or Ivy repository layout. Coursier's cache keeps `%2B` for `+` in folder
    * names, so the version is decoded.
    */
  def parse(path: Path): SourcesJar =
    path.parts.reverse.toList match
      case file :: version :: artifact :: _ if file == s"$artifact-$version$suffix" =>
        SourcesJar(path, Artifact(artifact), Present(Version(FileUri.percentDecode(version))))
      case file :: "srcs" :: version :: artifact :: _ if file == s"$artifact$suffix" =>
        SourcesJar(path, Artifact(artifact), Present(Version(FileUri.percentDecode(version))))
      case _ => SourcesJar(path, Artifact(path.name.getOrElse("").stripSuffix(suffix)), Absent)
