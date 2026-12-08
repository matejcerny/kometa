package kometa.scala3

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.util.zip.ZipFile
import kometa.*
import kyo.*
import scala.jdk.CollectionConverters.*
import scala.meta.Dialect
import scala.meta.dialects
import scala.util.Using

/** @param entry
  *   the file inside the jar, e.g. `cats/effect/IO.scala`
  */
final case class FailedEntry(entry: String, error: ParseError) derives CanEqual

/** A sources jar's definitions; `failures` are the Scala files that didn't parse. */
final case class OutlinedJar(definitions: Chunk[Definition], failures: Chunk[FailedEntry]) derives CanEqual

/** Outlines the Scala files in a dependency's sources jar. */
object JarOutliner:
  private val scala2Suffix = """.*_2\.\d+""".r

  /** Scala 2's own jars have no `_2.x` suffix. */
  private val scala2Jars = Set("scala-library", "scala-reflect", "scala-compiler")

  def outline(jar: Path, artifact: String, version: Maybe[String])(using
      Frame
  ): OutlinedJar < (Sync & Abort[FileSystemException]) =
    val dialect = this.dialect(artifact, version)
    Sync.defer:
      Abort.catching[IOException](FileIOException(jar, FileSystemOperation.Read, _)):
        Using.resource(ZipFile(jar.toString)): zip =>
          val outlined = Chunk
            .from(zip.entries.asScala.filter(_.getName.endsWith(".scala")))
            .map: entry =>
              val text = Using.resource(zip.getInputStream(entry))(stream => String(stream.readAllBytes(), UTF_8))
              val location = Location.Dependency(jar, artifact, version, entry.getName)
              Scala3Language.outline(location, text, dialect).left.map(FailedEntry(entry.getName, _))
          val (failures, definitions) = outlined.partitionMap(identity)
          OutlinedJar(definitions.flatten, failures)
  end outline

  // Scala 2.13 syntax also parses every 2.12 jar we tried.
  private def dialect(artifact: String, version: Maybe[String]): Dialect =
    val scala2 = scala2Suffix.matches(artifact) || (scala2Jars(artifact) && version.exists(_.startsWith("2.")))
    if scala2 then dialects.Scala213 else dialects.Scala3
end JarOutliner
