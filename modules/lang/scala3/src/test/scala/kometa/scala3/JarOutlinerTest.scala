package kometa.scala3

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8
import java.util.zip.{ ZipEntry, ZipOutputStream }
import kometa.domain.*
import kometa.scala3.domain.OutlinedJar
import kyo.*
import kyo.test.*
import scala.util.Using

class JarOutlinerTest extends Test[Any]:
  "a jar's Scala files are outlined with the jar's coordinates and their entry" in:
    for
      jar <- write(
        "cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n",
        "cats/effect/Java.java" -> "class Java {}\n",
        "META-INF/MANIFEST.MF" -> "Manifest-Version: 1.0\n"
      )
      outlined <- JarOutliner.outline(jar, artifact = Artifact("cats-effect_3"), version = Present(Version("3.7.1")))
    yield
      val location =
        Location.Dependency(
          jar,
          Artifact("cats-effect_3"),
          Present(Version("3.7.1")),
          entry = JarEntry("cats/effect/IO.scala")
        )
      val expected = Chunk(
        Definition(
          DefinitionName("cats.effect.IO"),
          Kind.Class,
          location,
          line = SourceLine(3),
          LineRange(SourceLine(3), SourceLine(3)),
          Signature("class IO")
        )
      )
      assert(outlined == OutlinedJar(expected, failures = Chunk.empty), outlined.toString)

  "the artifact picks Scala 2 or Scala 3 syntax" in:
    val cases = Chunk(
      (Artifact("cats-core_2.13"), Present(Version("2.13.0")), "Scala2.scala"),
      (Artifact("sjson-new-core_2.12"), Present(Version("0.9.1")), "Scala2.scala"),
      (Artifact("scala-library"), Present(Version("2.13.18")), "Scala2.scala"),
      (Artifact("scala-reflect"), Present(Version("2.12.21")), "Scala2.scala"),
      (Artifact("scala-library"), Present(Version("3.9.0")), "Scala3.scala"),
      (Artifact("scala-collection-compat_3"), Present(Version("2.12.0")), "Scala3.scala"),
      (Artifact("smithy-models"), Absent, "Scala3.scala")
    )
    for
      jar <- write(
        "Scala2.scala" -> "object Names {\n  val enum = 1\n}\n",
        "Scala3.scala" -> "enum Color:\n  case Red\n"
      )
      parsed <- Kyo.foreach(cases): (artifact, version, _) =>
        JarOutliner.outline(jar, artifact, version).map(_.definitions.map(_.location).distinct)
    yield
      val expected =
        cases.map((artifact, version, entry) => Chunk(Location.Dependency(jar, artifact, version, JarEntry(entry))))
      assert(parsed == expected, parsed.mkString("\n"))

  "Scala 2 signatures print as Scala 2" in:
    for
      jar <- write("Names.scala" -> "object Names {\n  def given(enum: Int): Int = enum\n}\n")
      outlined <- JarOutliner.outline(jar, artifact = Artifact("scala-reflect"), version = Present(Version("2.13.18")))
    yield
      val signatures = outlined.definitions.map(_.signature)
      assert(signatures == Chunk("object Names", "def given(enum: Int): Int"), signatures.toString)

  "a file that doesn't parse is a failure; the others are still outlined" in:
    for
      jar <- write("Broken.scala" -> "object A:\n  def broken(: Int = 1\n", "Fine.scala" -> "object Fine\n")
      outlined <- JarOutliner.outline(jar, artifact = Artifact("cats-effect_3"), version = Present(Version("3.7.1")))
    yield
      val failures = outlined.failures.map(failure => (failure.entry.value, failure.error.message.takeWhile(_ != ' ')))
      assert(failures == Chunk(("Broken.scala", "2:14:")), outlined.failures.toString)
      assert(outlined.definitions.map(_.name) == Chunk("Fine"), outlined.definitions.toString)

  "Scala 3's capture checking parses in a Scala 3 jar" in:
    for
      jar <- write(
        "Iter.scala" -> "import language.experimental.captureChecking\ntrait Iter[+A]:\n  def it: IterableOnce[A]^\n"
      )
      outlined <- JarOutliner.outline(jar, artifact = Artifact("scala-library"), version = Present(Version("3.9.0")))
    yield
      val signatures = outlined.definitions.map(_.signature)
      assert(signatures == Chunk("trait Iter[+A]", "def it: IterableOnce[A]^"), outlined.toString)

  "a missing jar or one that isn't a zip fails" in:
    for
      notZip <- Path.run(Path.temp("kometa", ".jar").map(jar => jar.write("not a zip").andThen(jar)))
      missing <- Path.run(Path.tempDir("kometa").map(_ / "missing.jar"))
      results <- Kyo.foreach(Chunk(notZip, missing)): jar =>
        Abort.run[FileSystemException](JarOutliner.outline(jar, artifact = Artifact("cats-effect_3"), version = Absent))
    yield assert(results.forall(_.isFailure), results.toString)

  /** A temporary jar holding `entries`, each a name and its text. */
  private def write(entries: (String, String)*)(using Frame): Path < (Sync & Scope & Abort[FileSystemException]) =
    val bytes = ByteArrayOutputStream()
    Using.resource(ZipOutputStream(bytes)): zip =>
      entries.foreach: (name, text) =>
        zip.putNextEntry(ZipEntry(name))
        zip.write(text.getBytes(UTF_8))
    Path.run(Path.temp("kometa", ".jar").map(jar => jar.writeBytes(Span.from(bytes.toByteArray)).andThen(jar)))
end JarOutlinerTest
