package kometa.server

import kometa.domain.*
import kometa.server.domain.OutlinedJar
import kyo.*
import kyo.test.*

class JarOutlinerTest extends Test[Any]:
  "a jar's Scala and Java files are outlined with the jar's coordinates and their entry" in:
    for
      jar <- write(
        "cats/effect/IO.scala" -> "package cats.effect\n\nclass IO\n",
        "cats/effect/Java.java" -> "package cats.effect;\n\nclass Java {}\n",
        "META-INF/MANIFEST.MF" -> "Manifest-Version: 1.0\n"
      )
      outlined <- JarOutliner.outline(jar, artifact = Artifact("cats-effect_3"), version = Present(Version("3.7.1")))
    yield
      def definition(name: String, entry: String, signature: String): Definition =
        Definition(
          DefinitionName(name),
          Kind.Class,
          Location.Dependency(jar, Artifact("cats-effect_3"), Present(Version("3.7.1")), JarEntry(entry)),
          line = SourceLine(3),
          LineRange(SourceLine(3), SourceLine(3)),
          Signature(signature)
        )
      val expected = Chunk(
        definition("cats.effect.IO", "cats/effect/IO.scala", "class IO"),
        definition("cats.effect.Java", "cats/effect/Java.java", "class Java")
      )
      assert(outlined == OutlinedJar(expected, failures = Chunk.empty), outlined.toString)

  "a file that doesn't parse is a failure; the others are still outlined" in:
    for
      jar <- write(
        "Broken.scala" -> "object A:\n  def broken(: Int = 1\n",
        "Broken.java" -> "class B {\n",
        "Fine.scala" -> "object Fine\n"
      )
      outlined <- JarOutliner.outline(jar, artifact = Artifact("cats-effect_3"), version = Present(Version("3.7.1")))
    yield
      val failures = outlined.failures.map(failure => (failure.entry.value, failure.error.message.takeWhile(_ != ' ')))
      assert(failures == Chunk(("Broken.scala", "2:14:"), ("Broken.java", "1:9:")), outlined.failures.toString)
      assert(outlined.definitions.map(_.name) == Chunk("Fine"), outlined.definitions.toString)

  "a missing jar or one that isn't a zip fails" in:
    for
      notZip <- Path.run(Path.temp("kometa", ".jar").map(jar => jar.write("not a zip").andThen(jar)))
      missing <- Path.run(Path.tempDir("kometa").map(_ / "missing.jar"))
      results <- Kyo.foreach(Chunk(notZip, missing)): jar =>
        Abort.run[FileSystemException](JarOutliner.outline(jar, artifact = Artifact("cats-effect_3"), version = Absent))
    yield assert(results.forall(_.isFailure), results.toString)

  /** A temporary jar holding `entries`, each a name and its text. */
  private def write(entries: (String, String)*)(using Frame): Path < (Sync & Scope & Abort[FileSystemException]) =
    Path.run(Path.temp("kometa", ".jar")).map(jar => TestJar.write(jar, entries*).andThen(jar))
end JarOutlinerTest
