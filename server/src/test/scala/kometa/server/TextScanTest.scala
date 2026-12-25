package kometa.server

import java.util.regex.Pattern
import kometa.domain.{ Artifact, JarEntry, Location, SourceLine, SourcesJar, Version }
import kometa.server.domain.{ TextMatch, TextMatches }
import kyo.*
import kyo.test.*

class TextScanTest extends Test[Any]:
  "finds the lines matching the pattern, each with its jar, entry and line" in:
    for
      jar <- write("cats/effect/IO.scala" -> "package cats.effect\n\nclass IO:\n  def flatMap = ???\n")
      found <- TextScan.scan(Chunk(jar), Pattern.compile("flat"), limit = 10)
    yield
      val expected =
        Chunk(TextMatch(location(jar, "cats/effect/IO.scala"), SourceLine(4), "  def flatMap = ???", matchStart = 6))
      assert(found == TextMatches(expected, more = 0), found.toString)

  "searches Scala and Java files only" in:
    for
      jar <- write(
        "cats/effect/IO.scala" -> "class IO\n",
        "cats/effect/IOJava.java" -> "class IOJava {}\n",
        "cats/effect/IO.tasty" -> "class IO\n",
        "META-INF/MANIFEST.MF" -> "class IO\n"
      )
      found <- TextScan.scan(Chunk(jar), Pattern.compile("class"), limit = 10)
    yield
      val entries = found.matches.map(_.location.entry.value)
      assert(entries == Chunk("cats/effect/IO.scala", "cats/effect/IOJava.java"), found.toString)

  "stops at the limit and counts the other matching lines, each once" in:
    for
      jars <- Kyo.fill(2)(write("cats/effect/IO.scala" -> "class IO\nclass IOApp; class IOLocal\nclass IOFiber\n"))
      found <- TextScan.scan(jars, Pattern.compile("class"), limit = 2)
    yield
      val shown = found.matches.map(found => (found.location.jar, found.line.value))
      assert(shown == Chunk((jars(0).path, 1), (jars(0).path, 2)) && found.more == 4, found.toString)

  "orders matches by jar, then by entry name, then by line, whatever the order of the entries in the jar" in:
    for
      first <- write("fs2/io/IO.scala" -> "class IO\n", "cats/effect/IO.scala" -> "class IO\nclass IOApp\n")
      second <- write("cats/effect/IO.scala" -> "class IO\n")
      found <- TextScan.scan(Chunk(first, second), Pattern.compile("class"), limit = 10)
    yield
      val shown = found.matches.map(found => (found.location.jar, found.location.entry.value, found.line.value))
      val expected = Chunk(
        (first.path, "cats/effect/IO.scala", 1),
        (first.path, "cats/effect/IO.scala", 2),
        (first.path, "fs2/io/IO.scala", 1),
        (second.path, "cats/effect/IO.scala", 1)
      )
      assert(shown == expected, found.toString)

  "skips a jar that's missing or isn't a zip with a warning, and still scans the others" in:
    for
      notZip <- write()
      _ <- Path.run(notZip.path.write("not a zip"))
      missing <- Path.run(Path.tempDir("kometa")).map(folder => notZip.copy(path = folder / "missing-sources.jar"))
      good <- write("cats/effect/IO.scala" -> "class IO\n")
      logFolder <- Path.run(Path.tempDir("kometa-log"))
      log <- FileLog.init(logFolder)
      found <- Log.let(log)(TextScan.scan(Chunk(notZip, missing, good), Pattern.compile("class"), limit = 10))
      _ <- Log.flush
      logs <- Path.runReadOnly(logFolder.list.map(Kyo.foreach(_)(_.read))).map(_.mkString)
    yield
      val warned = Chunk(notZip, missing).forall: jar =>
        logs.linesIterator.exists(line => line.contains(" WARN ") && line.contains(s"Could not read ${jar.path}:"))
      assert(found.matches.map(_.location.jar) == Chunk(good.path) && warned, s"$found\n$logs")

  "reads the jars in parallel" in:
    for
      folder <- Path.run(Path.tempDir("kometa"))
      jars = Chunk("first", "second").map: name =>
        SourcesJar(folder / s"$name-sources.jar", artifact = Artifact(name), version = Absent)
      _ <- Kyo.foreachDiscard(jars)(jar => Command("mkfifo", jar.path.toString).stdin("").waitForSuccess)
      scanning <- Fiber.init(TextScan.scan(jars, Pattern.compile("class"), limit = 10))
      // Opening a pipe waits for the other end, so the second jar opens only while the first is open too.
      secondOpened <- Latch.init(1)
      second <- Fiber.init(Path.run(jars(1).path.write("")).andThen(secondOpened.release))
      opened <- Abort.run[Timeout](Async.timeout(5.seconds)(secondOpened.await))
      // Never interrupted, so every pipe gets both ends and nothing hangs when the scan is sequential.
      first <- Fiber.init(Path.run(jars(0).path.write("")))
      found <- scanning.get
      _ <- first.get
      _ <- second.get
    yield assert(opened.isSuccess && found == TextMatches(Chunk.empty, more = 0), s"$opened $found")

  private def location(jar: SourcesJar, entry: String): Location.Dependency =
    Location.Dependency(jar.path, jar.artifact, jar.version, JarEntry(entry))

  private def write(entries: (String, String)*)(using Frame): SourcesJar < (Sync & Scope & Abort[FileSystemException]) =
    Path
      .run(Path.temp("kometa", "-sources.jar"))
      .map(path => SourcesJar(path, artifact = Artifact("cats-effect_3"), version = Present(Version("3.7.1"))))
      .map(jar => TestJar.write(jar.path, entries*).andThen(jar))
end TextScanTest
