package kometa.domain

import java.nio.charset.StandardCharsets.UTF_8
import kyo.*
import scala.util.matching.Regex

/** A `file:` URI, or another URI sbt reports in its place. */
opaque type FileUri = String

object FileUri:
  private val unescaped: Set[Char] = (('a' to 'z') ++ ('A' to 'Z') ++ ('0' to '9') ++ "-._~/").toSet
  private val escapedRun = "(%[0-9A-Fa-f]{2})+".r

  def apply(value: String): FileUri = value

  given CanEqual[FileUri, FileUri] = CanEqual.derived

  extension (uri: FileUri) def value: String = uri

  def fromPath(path: Path): FileUri =
    "file://" + path.toString.getBytes(UTF_8).map(byte => percentEncode(byte)).mkString

  /** Accepts both `file:/path`, as sbt writes it, and `file:///path`. */
  def toPath(uri: FileUri): Maybe[Path] =
    if !uri.startsWith("file:") then Absent
    else
      val afterScheme = uri.stripPrefix("file:")
      val path = if afterScheme.startsWith("//") then afterScheme.drop(2).dropWhile(_ != '/') else afterScheme
      Present(Path(percentDecode(path)))

  private def percentEncode(byte: Byte): String =
    val char = (byte & 0xff).toChar
    if unescaped.contains(char) then char.toString else f"%%${byte & 0xff}%02X"

  def percentDecode(text: String): String =
    escapedRun.replaceAllIn(
      text,
      run =>
        val bytes = run.matched.grouped(3).map(escape => Integer.parseInt(escape.drop(1), 16).toByte).toArray
        Regex.quoteReplacement(String(bytes, UTF_8))
    )
end FileUri
