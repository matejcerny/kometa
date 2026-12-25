package kometa.server

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8
import java.util.zip.{ ZipEntry, ZipOutputStream }
import kyo.*
import scala.util.Using

object TestJar:
  /** Writes a jar at `path` holding only `entries`, each a name and its text or bytes. */
  def write(path: Path, entries: (String, String | Array[Byte])*)(using
      Frame
  ): Unit < (Sync & Abort[FileSystemException]) =
    val bytes = ByteArrayOutputStream()
    Using.resource(ZipOutputStream(bytes)): zip =>
      entries.foreach: (name, content) =>
        zip.putNextEntry(ZipEntry(name))
        zip.write(content match
          case text: String     => text.getBytes(UTF_8)
          case raw: Array[Byte] => raw)
    Path.run(path.writeBytes(Span.from(bytes.toByteArray), Path.WriteOptions(createFolders = true)))
