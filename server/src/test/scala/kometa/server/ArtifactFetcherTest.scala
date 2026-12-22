package kometa.server

import kometa.domain.{ Artifact, SourcesJar, Version }
import kometa.server.domain.{ Coordinates, FetchFailed }
import kyo.*
import kyo.test.*

class ArtifactFetcherTest extends Test[Any]:
  private val catsCore = "org.typelevel::cats-core:2.10.0"
  private val cache = "/cache/https/repo1.maven.org/maven2"

  "the sources jar is the one cs prints" in:
    val printed = s"$cache/org/typelevel/cats-core_3/2.10.0/cats-core_3-2.10.0-sources.jar"
    for
      cs <- fakeCs(s"fetch -q --sources --intransitive $catsCore", answer = s"echo $printed")
      coordinates <- Abort.get(Coordinates.parse(catsCore))
      found <- ArtifactFetcher.coursier(cs).sourcesJar(coordinates)
    yield
      val expected = SourcesJar(Path(printed), Artifact("cats-core_3"), Present(Version("2.10.0")))
      assert(found == Present(expected), found.toString)

  "the jars are the ones cs prints, the artifact's first" in:
    val printed = Chunk(
      s"$cache/org/typelevel/cats-core_3/2.10.0/cats-core_3-2.10.0.jar",
      s"$cache/org/typelevel/cats-kernel_3/2.10.0/cats-kernel_3-2.10.0.jar"
    )
    for
      cs <- fakeCs(s"fetch -q $catsCore", answer = printed.map(path => s"echo $path").mkString("\n"))
      coordinates <- Abort.get(Coordinates.parse(catsCore))
      found <- ArtifactFetcher.coursier(cs).jars(coordinates)
    yield assert(found == printed.map(Path(_)), found.toString)

  "no output means no sources jar is published" in:
    for
      cs <- fakeCs(s"fetch -q --sources --intransitive $catsCore", answer = "exit 0")
      coordinates <- Abort.get(Coordinates.parse(catsCore))
      found <- ArtifactFetcher.coursier(cs).sourcesJar(coordinates)
    yield assert(found == Absent, found.toString)

  "a failed call fails with cs's first error line" in:
    val answer =
      """echo "Resolution error: Error downloading no.such:thing:1.0" >&2
        |echo "  not found: https://repo1.maven.org/maven2/no/such/thing/1.0/thing-1.0.pom" >&2
        |exit 1""".stripMargin
    for
      cs <- fakeCs("fetch -q no.such:thing:1.0", answer)
      coordinates <- Abort.get(Coordinates.parse("no.such:thing:1.0"))
      failed <- Abort.run[FetchFailed](ArtifactFetcher.coursier(cs).jars(coordinates))
    yield assert(
      failed == Result.fail(FetchFailed("Resolution error: Error downloading no.such:thing:1.0")),
      failed.toString
    )

  "a missing cs fails with advice to install Coursier" in:
    for
      folder <- Path.run(Path.tempDir("kometa-cs"))
      coordinates <- Abort.get(Coordinates.parse(catsCore))
      failed <- Abort.run[FetchFailed](ArtifactFetcher.coursier((folder / "cs").toString).sourcesJar(coordinates))
    yield
      val expected = FetchFailed(
        s"Couldn't find `${folder / "cs"}`. Install Coursier and put `cs` on PATH: " +
          "https://get-coursier.io/docs/cli-installation"
      )
      assert(failed == Result.fail(expected), failed.toString)

  "an interrupted call stops cs" in:
    for
      folder <- Path.run(Path.tempDir("kometa-cs"))
      pidFile = folder / "pid"
      // Like the installed `cs`, a script that execs the real program.
      cs <- fakeCs(s"fetch -q $catsCore", answer = s"echo $$$$ > $pidFile\nexec sleep 60")
      coordinates <- Abort.get(Coordinates.parse(catsCore))
      fetching <- Fiber.init(ArtifactFetcher.coursier(cs).jars(coordinates))
      pid <- poll(Path.runReadOnly(pidFile.exists.map(exists => if exists then pidFile.read else "")))(_.endsWith("\n"))
      _ <- fetching.interrupt
      stopped <- Abort.run[Timeout](Async.timeout(5.seconds)(poll(running(pid.trim))(alive => !alive)))
    yield assert(stopped.isSuccess, s"cs is still running as process ${pid.trim}")

  /** `read`'s first value that is `done`. */
  private def poll[A](read: => A < (Async & Abort[Any]))(done: A => Boolean)(using Frame): A < (Async & Abort[Any]) =
    read.map(value => if done(value) then value else Async.sleep(10.millis).andThen(poll(read)(done)))

  private def running(pid: String)(using Frame): Boolean < (Async & Abort[Any]) =
    Command("kill", "-0", pid).stdin("").waitFor.map(_.isSuccess)

  /** A `cs` that runs the shell code `answer` when called with `arguments`, and fails otherwise. */
  private def fakeCs(arguments: String, answer: String)(using Frame): String < (Async & Scope & Abort[Any]) =
    for
      folder <- Path.run(Path.tempDir("kometa-cs"))
      program = folder / "cs"
      _ <- Path.run(
        program.write(
          s"""#!/bin/sh
             |if [ "$$*" != "$arguments" ]; then echo "Unexpected arguments: $$*" >&2; exit 2; fi
             |$answer
             |""".stripMargin
        )
      )
      _ <- Command("chmod", "+x", program.toString).stdin("").waitForSuccess
    yield program.toString
end ArtifactFetcherTest
