package kometa.server

import java.io.IOException
import java.nio.charset.StandardCharsets.UTF_8
import java.util.regex.{ Matcher, Pattern }
import java.util.zip.ZipFile
import kometa.domain.{ JarEntry, Location, SourceLine, SourcesJar }
import kometa.server.domain.{ TextMatch, TextMatches }
import kyo.*
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.Exception.catching

/** Lines matching a regex in dependencies' sources jars. */
private[server] object TextScan:

  /** Character reads matching one line may take; ordinary patterns take far fewer. */
  private val maxReads = 100_000_000

  /** Matching a line took over `maxReads` reads. */
  final class TooSlow extends RuntimeException

  /** Matching a line overflowed the stack. */
  final class TooDeep extends RuntimeException

  /** The first `limit` lines matching `pattern` in `jars`, and how many more lines matched. */
  def scan(jars: Chunk[SourcesJar], pattern: Pattern, limit: Int)(using
      Frame
  ): TextMatches < (Async & Abort[TooSlow | TooDeep]) =
    Async
      .foreach(jars)(scan(_, pattern, limit))
      .map: scanned =>
        val matches = scanned.flatMap(_.matches)
        val shown = matches.take(limit)
        TextMatches(shown, more = scanned.map(_.more).sum + matches.size - shown.size)

  /** Like `scan` for one jar, or nothing when it's unreadable. */
  private def scan(jar: SourcesJar, pattern: Pattern, limit: Int)(using
      Frame
  ): TextMatches < (Sync & Abort[TooSlow | TooDeep]) =
    Abort.recover[IOException](error =>
      Log.warn(s"Could not read ${jar.path}: ${error.getMessage}").andThen(TextMatches(Chunk.empty, more = 0))
    ):
      Sync.defer(Abort.catching[IOException | TooSlow | TooDeep](matches(jar, pattern, limit)))

  private def matches(jar: SourcesJar, pattern: Pattern, limit: Int): TextMatches =
    Using.resource(ZipFile(jar.path.toString)): zip =>
      val matcher = pattern.matcher("")
      val matching =
        zip.entries.asScala
          .filter(entry => isSource(entry.getName))
          .toVector
          .sortBy(_.getName)
          .iterator
          .flatMap: entry =>
            val text = Using.resource(zip.getInputStream(entry))(stream => String(stream.readAllBytes(), UTF_8))
            val location: Location.Dependency =
              Location.Dependency(jar.path, jar.artifact, jar.version, JarEntry(entry.getName))
            text.linesIterator.zipWithIndex.flatMap: (line, index) =>
              Option.when(find(matcher.reset(Budgeted(line))))(
                TextMatch(location, SourceLine(index + 1), line, matcher.start)
              )
      matching.foldLeft(TextMatches(Chunk.empty, more = 0)): (found, next) =>
        if found.matches.size < limit then found.copy(matches = found.matches.append(next))
        else found.copy(more = found.more + 1)

  /** `matcher.find()`, throwing `TooDeep` on stack overflow, which kyo and `Try` treat as fatal. */
  private def find(matcher: Matcher): Boolean =
    catching(classOf[StackOverflowError]).opt(matcher.find()).getOrElse(throw TooDeep())

  private def isSource(entry: String): Boolean = entry.endsWith(".scala") || entry.endsWith(".java")

  /** `line`, throwing `TooSlow` past `maxReads` reads: `java.util.regex` has no timeout. */
  private final class Budgeted(line: String) extends CharSequence:
    private var reads = 0
    def length(): Int = line.length
    def charAt(index: Int): Char =
      reads += 1
      if reads > maxReads then throw TooSlow()
      line.charAt(index)
    def subSequence(start: Int, end: Int): CharSequence = line.subSequence(start, end)
    override def toString: String = line
end TextScan
