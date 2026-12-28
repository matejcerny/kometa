package kometa.server

import kometa.domain.Version
import kometa.server.domain.{ FetchFailed, LatestVersions }
import kyo.*
import kyo.test.*

class ArtifactFinderTest extends Test[Any]:
  "the completions are the lines cs prints" in:
    for
      cs <- FakeCs("complete-dep -q -- io.getkyo:kyo-co", answer = "echo kyo-combinators_3\necho kyo-core_3")
      found <- ArtifactFinder.coursier(cs).complete("io.getkyo:kyo-co")
    yield assert(found == Chunk("kyo-combinators_3", "kyo-core_3"), found.toString)

  "no output means nothing completes the prefix" in:
    for
      cs <- FakeCs("complete-dep -q -- no.such.org", answer = "exit 0")
      found <- ArtifactFinder.coursier(cs).complete("no.such.org")
    yield assert(found.isEmpty, found.toString)

  "a failed completion fails with cs's first error line" in:
    val answer =
      """echo "Exception in thread \"main\" java.lang.Exception: Malformed input 'a::b:'" >&2
        |echo "  at coursier.cli.complete.Complete$.run(Complete.scala:38)" >&2
        |exit 1""".stripMargin
    for
      cs <- FakeCs("complete-dep -q -- a::b:", answer)
      failed <- Abort.run[FetchFailed](ArtifactFinder.coursier(cs).complete("a::b:"))
    yield assert(
      failed == Result.fail(FetchFailed("Exception in thread \"main\" java.lang.Exception: Malformed input 'a::b:'")),
      failed.toString
    )

  "a missing cs fails the completion with advice to install Coursier" in:
    for
      folder <- Path.run(Path.tempDir("kometa-cs"))
      failed <- Abort.run[FetchFailed](ArtifactFinder.coursier((folder / "cs").toString).complete("io.getkyo:"))
    yield assert(failed == Result.fail(notFound(folder / "cs")), failed.toString)

  "the latest stable version and a newer pre-release come from the listed versions" in:
    latestOf("io.getkyo", "kyo-core_3")("0.18.0", "0.19.0", "1.0.0-RC1", "1.0.0-RC7").map: found =>
      assert(found == LatestVersions.Stable(Version("0.19.0"), Present(Version("1.0.0-RC7"))), found.toString)

  "a qualifier that names no pre-release is stable" in:
    latestOf("io.netty", "netty-all")(
      "4.1.0.Beta8",
      "4.1.0.CR7",
      "4.1.0.Final",
      "4.2.21.Final",
      "4.2.22.Final",
      "5.0.0.Alpha1",
      "5.0.0.Alpha2"
    ).map: found =>
      assert(
        found == LatestVersions.Stable(Version("4.2.22.Final"), Present(Version("5.0.0.Alpha2"))),
        found.toString
      )

  "a final release is stable and a release candidate isn't" in:
    latestOf("org.hibernate.orm", "hibernate-core")("7.2.0.CR1", "7.2.0.Final", "8.0.0.Alpha1", "8.0.0.CR3").map:
      found =>
        assert(
          found == LatestVersions.Stable(Version("7.2.0.Final"), Present(Version("8.0.0.CR3"))),
          found.toString
        )

  "of equal numbers with different stable qualifiers, the last listed is the latest" in:
    latestOf("com.google.guava", "guava")("33.7.2-android", "33.7.2-jre", "33.8.0-android", "33.8.0-jre").map: found =>
      assert(found == LatestVersions.Stable(Version("33.8.0-jre"), Absent), found.toString)

  "a pre-release's number counts as a number" in:
    latestOf("io.getkyo", "kyo-core_3")("1.0.0-RC10", "1.0.0-RC9").map: found =>
      assert(found == LatestVersions.PreReleasesOnly(Version("1.0.0-RC10")), found.toString)

  "a release candidate is newer than a milestone" in:
    latestOf("io.getkyo", "kyo-core_3")("1.0.0-RC1", "1.0.0-M5").map: found =>
      assert(found == LatestVersions.PreReleasesOnly(Version("1.0.0-RC1")), found.toString)

  "snapshots and development builds are pre-releases" in:
    latestOf("io.getkyo", "kyo-core_3")("1.1.0-SNAPSHOT", "1.2.0+3-1a2b3c4d").map: found =>
      assert(found == LatestVersions.PreReleasesOnly(Version("1.2.0+3-1a2b3c4d")), found.toString)

  "with only pre-releases, the newest is the answer" in:
    latestOf("io.getkyo", "kyo-browser_3")("1.0.0-RC6", "1.0.0-RC7").map: found =>
      assert(found == LatestVersions.PreReleasesOnly(Version("1.0.0-RC7")), found.toString)

  "no listed versions means none are published" in:
    latestOf("io.getkyo", "kyo-nothing_3")().map: found =>
      assert(found == LatestVersions.NoVersions, found.toString)

  /** What `latestVersions` answers for `org`'s `name` when `cs` lists `versions`. */
  private def latestOf(org: String, name: String)(versions: String*)(using
      Frame
  ): LatestVersions < (Async & Abort[FetchFailed]) =
    val finder = FakeFinder(completions =
      prefix =>
        if prefix == s"$org:$name:" then Result.succeed(Chunk.from(versions))
        else Result.fail(FetchFailed(s"Unexpected prefix $prefix."))
    )
    finder.latestVersions(org, name)

  private def notFound(program: Path): FetchFailed =
    FetchFailed(
      s"Couldn't find `$program`. Install Coursier and put `cs` on PATH: https://get-coursier.io/docs/cli-installation"
    )
end ArtifactFinderTest
