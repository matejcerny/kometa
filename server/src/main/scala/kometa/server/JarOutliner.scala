package kometa.server

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.util.zip.ZipFile
import kometa.domain.*
import kometa.javalang.JavaLanguage
import kometa.scala3.Scala3Language
import kometa.server.domain.{ FailedEntry, OutlinedJar }
import kyo.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** Outlines the Scala and Java files in a dependency's sources jar. */
object JarOutliner:
  def outline(jar: Path, artifact: Artifact, version: Maybe[Version])(using
      Frame
  ): OutlinedJar < (Sync & Abort[FileSystemException]) =
    Sync.defer:
      Abort.catching[IOException](FileIOException(jar, FileSystemOperation.Read, _)):
        Using.resource(ZipFile(jar.toString)): zip =>
          val outlined = Chunk
            .from(zip.entries.asScala)
            .flatMap: entry =>
              Chunk
                .from(outliner(entry.getName))
                .map: outline =>
                  val text = Using.resource(zip.getInputStream(entry))(stream => String(stream.readAllBytes(), UTF_8))
                  val location = Location.Dependency(jar, artifact, version, JarEntry(entry.getName))
                  outline(location, text).left.map(FailedEntry(JarEntry(entry.getName), _))
          val (failures, definitions) = outlined.partitionMap(identity)
          OutlinedJar(definitions.flatten, failures)
  end outline

  private def outliner(entry: String): Option[(Location, String) => Either[ParseError, Chunk[Definition]]] =
    if entry.endsWith(".scala") then Some(Scala3Language.outline)
    else if entry.endsWith(".java") then Some(JavaLanguage.outline)
    else None
end JarOutliner
