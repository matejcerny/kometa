package kometa.server

import kometa.domain.{ Artifact, SourcesJar, Version }
import kometa.server.domain.{ Coordinates, FetchFailed }
import kyo.*
import kyo.test.*

class ArtifactSourcesTest extends Test[Any]:
  private val stable = "org.typelevel::cats-core:latest.stable"
  private val release = "org.typelevel::cats-core:latest.release"

  "a versionless artifact fetches its latest stable version, the last listed of equal ones" in:
    val finder = listing("com.google.guava:guava:", "33.8.0-android", "33.8.0-jre", "33.9.0-rc1")
    val fetcher = answering("com.google.guava:guava:33.8.0-jre" -> Result.succeed(Present(jar("33.8.0-jre"))))
    sourcesJar("com.google.guava:guava", fetcher, finder).map: found =>
      assert(found == Right(jar("33.8.0-jre")), found.toString)

  "a qualifier that names no pre-release, like .Final, is stable" in:
    val finder = listing("io.netty:netty-all:", "4.1.0.CR7", "4.2.22.Final", "5.0.0.Alpha2")
    val fetcher = answering("io.netty:netty-all:4.2.22.Final" -> Result.succeed(Present(jar("4.2.22.Final"))))
    sourcesJar("io.netty:netty-all", fetcher, finder).map: found =>
      assert(found == Right(jar("4.2.22.Final")), found.toString)

  "a versionless :: artifact with only pre-releases fetches the newest of its _3 artifact" in:
    val finder = listing("io.getkyo:kyo-browser_3:", "1.0.0-RC6", "1.0.0-RC7")
    val fetcher = answering("io.getkyo:kyo-browser_3:1.0.0-RC7" -> Result.succeed(Present(jar("1.0.0-RC7"))))
    sourcesJar("io.getkyo::kyo-browser", fetcher, finder).map: found =>
      assert(found == Right(jar("1.0.0-RC7")), found.toString)

  "a versionless artifact without versions is an error naming it" in:
    sourcesJar("io.getkyo::kyo-nothing", answering(), listing("io.getkyo:kyo-nothing_3:")).map: found =>
      val expected =
        "No versions of io.getkyo::kyo-nothing found. Check it with find-artifact; a repository may be unreachable."
      assert(found == Left(expected), found.toString)

  "a failed version listing is an error with cs's message" in:
    sourcesJar("org.typelevel::cats-core", answering()).map: found =>
      assert(found == Left("Listed org.typelevel:cats-core_3:."), found.toString)

  "a missing sources jar is an error naming the pinned coordinates" in:
    val fetcher = answering("org.typelevel:cats-core_3:2.13.0" -> Result.succeed(Absent))
    sourcesJar("org.typelevel::cats-core", fetcher, listing("org.typelevel:cats-core_3:", "2.13.0")).map: found =>
      assert(found == Left("No sources jar is published for org.typelevel:cats-core_3:2.13.0."), found.toString)

  "an explicit latest.stable is fetched once as given" in:
    val fetcher = answering(
      stable -> Result.fail(FetchFailed("no stable")),
      release -> Result.succeed(Present(jar("1.0.0-RC7")))
    )
    sourcesJar(stable, fetcher).map: found =>
      assert(found == Left("no stable"), found.toString)

  "a versionless ::: artifact is fetched at latest.stable" in:
    val fetcher =
      answering("org.scalameta:::semanticdb-scalac:latest.stable" -> Result.succeed(Present(jar("4.9.9"))))
    sourcesJar("org.scalameta:::semanticdb-scalac", fetcher).map: found =>
      assert(found == Right(jar("4.9.9")), found.toString)

  "an explicit version is fetched as given, without fallback" in:
    val explicit = "org.typelevel::cats-core:2.10.0"
    val fetcher = answering(
      explicit -> Result.fail(FetchFailed("no 2.10.0")),
      release -> Result.succeed(Present(jar("1.0.0-RC7")))
    )
    sourcesJar(explicit, fetcher).map: found =>
      assert(found == Left("no 2.10.0"), found.toString)

  "an explicit latest.release is fetched as given" in:
    val fetcher = answering(release -> Result.succeed(Present(jar("1.0.0-RC7"))))
    sourcesJar(release, fetcher).map: found =>
      assert(found == Right(jar("1.0.0-RC7")), found.toString)

  private def jar(version: String): SourcesJar =
    SourcesJar(Path(s"/cache/cats-core_3-$version-sources.jar"), Artifact("cats-core_3"), Present(Version(version)))

  /** `artifact`'s sources jar; by default, listing versions fails. */
  private def sourcesJar(
      artifact: String,
      fetcher: ArtifactFetcher,
      finder: ArtifactFinder = FakeFinder(completions = prefix => Result.fail(FetchFailed(s"Listed $prefix.")))
  )(using Frame): Either[String, SourcesJar] < Async =
    ArtifactSources.sourcesJar(artifact, combined = Chunk.empty, fetcher, finder)

  /** Lists `versions` for `prefix`; any other prefix fails. */
  private def listing(prefix: String, versions: String*): ArtifactFinder =
    FakeFinder(completions =
      asked =>
        if asked == prefix then Result.succeed(Chunk.from(versions))
        else Result.fail(FetchFailed(s"Unexpected prefix $asked."))
    )

  /** Answers each coordinates with its result; any other coordinates fail. */
  private def answering(answers: (String, Result[FetchFailed, Maybe[SourcesJar]])*): ArtifactFetcher =
    new ArtifactFetcher:
      def sourcesJar(coordinates: Coordinates)(using Frame): Maybe[SourcesJar] < (Async & Abort[FetchFailed]) =
        Abort.get(
          answers
            .collectFirst { case (value, result) if value == coordinates.value => result }
            .getOrElse(Result.fail(FetchFailed(s"Unexpected ${coordinates.value}.")))
        )

      def jars(coordinates: Coordinates)(using Frame): Chunk[Path] < (Async & Abort[FetchFailed]) =
        Abort.fail(FetchFailed("No jars."))
end ArtifactSourcesTest
