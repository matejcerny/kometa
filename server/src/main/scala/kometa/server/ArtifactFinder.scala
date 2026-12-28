package kometa.server

import kometa.server.domain.{ FetchFailed, LatestVersions }
import kyo.*

/** Looks up what the repositories `cs` uses publish. */
private[server] trait ArtifactFinder:
  /** What `cs complete-dep` completes `prefix` to: orgs, names, or versions. */
  def complete(prefix: String)(using Frame): Chunk[String] < (Async & Abort[FetchFailed])

  /** The latest versions of `org`'s `name`, e.g. `cats-core_3`, among those `complete` lists. */
  final def latestVersions(org: String, name: String)(using Frame): LatestVersions < (Async & Abort[FetchFailed]) =
    complete(s"$org:$name:").map(LatestVersions.of)

private[server] object ArtifactFinder:
  /** Runs `program`, Coursier's `cs` command-line tool. */
  def coursier(program: String): ArtifactFinder = Coursier(program)

  final private class Coursier(program: String) extends ArtifactFinder:
    // `--`: a prefix starting with `-` isn't read as an option.
    def complete(prefix: String)(using Frame): Chunk[String] < (Async & Abort[FetchFailed]) =
      CoursierCommand.run(program, "complete-dep", "-q", "--", prefix)
