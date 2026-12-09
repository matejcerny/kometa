package kometa.sbt

import kometa.domain.{ Artifact, SourcesJar, Version }
import kyo.*
import kyo.test.*

class SourcesJarPathTest extends Test[Any]:
  "parse reads artifact and version from a Maven layout" in:
    val path =
      Path("/cache/https/repo1.maven.org/maven2/org/typelevel/cats-effect_3/3.7.1/cats-effect_3-3.7.1-sources.jar")
    assert(SourcesJarPath.parse(path) == SourcesJar(path, Artifact("cats-effect_3"), Present(Version("3.7.1"))))

  "parse reads artifact and version from an Ivy layout, ignoring the organization" in:
    val path = Path("/home/.ivy2/local/org.example/models_3/0.1.0-SNAPSHOT/srcs/models_3-sources.jar")
    assert(SourcesJarPath.parse(path) == SourcesJar(path, Artifact("models_3"), Present(Version("0.1.0-SNAPSHOT"))))

  "parse takes the file name as the artifact, with no version, from another layout" in:
    val path = Path("/work/lib/models_3-0.1.0-sources.jar")
    assert(SourcesJarPath.parse(path) == SourcesJar(path, Artifact("models_3-0.1.0"), Absent))

  "parse decodes a version coursier stored percent-encoded" in:
    val path = Path(
      "/cache/org/scala-js/scalajs-scalalib_2.13/2.13.16%2B1.18.2/scalajs-scalalib_2.13-2.13.16%2B1.18.2-sources.jar"
    )
    assert(
      SourcesJarPath
        .parse(path) == SourcesJar(path, Artifact("scalajs-scalalib_2.13"), Present(Version("2.13.16+1.18.2")))
    )

end SourcesJarPathTest
