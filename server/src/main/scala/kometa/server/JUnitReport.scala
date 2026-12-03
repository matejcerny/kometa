package kometa.server

import kyo.*
import scala.io.Source
import scala.util.Try
import scala.xml.Node
import scala.xml.parsing.ConstructingParser

/** A test that failed or errored, from sbt's JUnit XML report. */
final case class FailedTest(className: String, name: String, message: String) derives CanEqual

/** sbt's JUnit XML reports, one per test class. */
private[kometa] object JUnitReport:
  // sbt drops a color code's ESC when it writes a report.
  private val colorCode = "\u001b?\\[[0-9]+(;[0-9]+)*m".r
  // sbt wraps a forked test's throwable: sbt 1 once, sbt 2 twice.
  private val forkPrefix =
    "^(sbt\\.(ForkMain\\$ForkError|internal\\.worker1\\.(ForkTestMain\\$ForkError|PersistedException)): )+".r

  /** Both names sbt gives a class's report, the second with `legacyTestReport`. */
  def files(folder: Path, className: String): Chunk[Path] =
    val name = className.replaceAll("\\s+", "-")
    Chunk(folder / s"TEST-$name.xml", folder / s"$name.xml")

  /** Whether the report at `file` was written at or after `start`; false when it's missing. */
  def writtenSince(file: Path, start: Instant)(using Frame): Boolean < PathRead =
    file.exists.map(exists => if exists then file.stat.map(_.lastModifiedMs >= start.toDuration.toMillis) else false)

  /** The failed tests in the report at `file`; none when it's missing or not a report. */
  def read(file: Path)(using Frame): Chunk[FailedTest] < Sync =
    Abort.recover[FileSystemException](_ => Chunk.empty[FailedTest])(Path.runReadOnly(file.read).map(failures))

  /** The failed tests in a report; none when `xml` isn't one. */
  def failures(xml: String): Chunk[FailedTest] =
    root(xml).fold(Chunk.empty): suite =>
      Chunk.from(
        for
          testcase <- suite \ "testcase"
          problem <- testcase.child
          if problem.label == "failure" || problem.label == "error"
        yield FailedTest(testcase \@ "classname", testcase \@ "name", message(problem))
      )

  /** The throwable sbt printed, without its stack trace; the `message` attribute when sbt printed none. */
  private def message(problem: Node): String =
    // An attribute's newlines read back as spaces; the printed throwable keeps them.
    val printed = problem.text.linesIterator.takeWhile(line => !line.startsWith("\tat ")).mkString("\n").trim
    val text = if printed.nonEmpty then printed else problem \@ "message"
    colorCode.replaceAllIn(forkPrefix.replaceFirstIn(text, ""), "")

  private def root(xml: String): Maybe[Node] =
    val parser = Parser(xml)
    // `document` answers null when the input doesn't start with `<`.
    val document = Try(parser.initialize.document()).toOption.flatMap(Option(_))
    Maybe.fromOption(document.filter(_ => !parser.malformed).flatMap(parsed => Option(parsed.docElem)))

  /** Records syntax errors instead of printing them. */
  private final class Parser(xml: String) extends ConstructingParser(Source.fromString(xml), preserveWS = true):
    var malformed = false

    // The default loads a DTD from its URL, which Scala Native can't link.
    override def externalSource(systemId: String): Source = Source.fromString("")

    override def reportSyntaxError(pos: Int, str: String): Unit = malformed = true
end JUnitReport
