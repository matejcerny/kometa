import java.nio.charset.StandardCharsets.UTF_8
import java.util.zip.ZipFile
import sbt.*
import sbt.librarymanagement.{ ModuleReport, UpdateReport }
import scala.jdk.CollectionConverters.*
import scala.util.Using

// The license and NOTICE texts of every runtime library, as Apache 2.0 section 4 asks.
object ThirdPartyNotices:
  // Upstream texts for libraries whose jars ship none, by directory under `project/notices`.
  private val upstreamProjects: Seq[(String, Seq[String])] = Seq(
    "asm" -> Seq("org.ow2.asm:asm"),
    "fansi" -> Seq("com.lihaoyi:fansi"),
    "fastparse" -> Seq("com.lihaoyi:fastparse"),
    "geny" -> Seq("com.lihaoyi:geny"),
    "jopt-simple" -> Seq("net.sf.jopt-simple:jopt-simple"),
    "kyo" -> Seq("io.getkyo"),
    "portable-scala-reflect" -> Seq("org.portable-scala:portable-scala-reflect"),
    "pprint" -> Seq("com.lihaoyi:pprint"),
    "scala3" -> Seq("org.scala-lang:scala3-library", "org.scala-lang:scala-library"),
    "scala-xml" -> Seq("org.scala-lang.modules:scala-xml"),
    "scalameta" -> Seq("common", "common2", "io", "parsers", "scalameta", "trees", "trees2")
      .map(name => s"org.scalameta:$name"),
    "sourcecode" -> Seq("com.lihaoyi:sourcecode")
  )

  private val projectByModule: Map[String, String] =
    upstreamProjects.flatMap((project, modules) => modules.map(_ -> project)).toMap

  private val licenseEntry = "(META-INF/)?LICENSE(\\.txt|\\.md)?".r
  private val noticeEntry = "(META-INF/)?NOTICE(\\.txt|\\.md)?".r
  private val separator = "=" * 80

  private final case class Library(module: ModuleID, licenseNames: Seq[String], licenseText: String, noticeText: String)

  def write(report: UpdateReport, noticesDirectory: File, output: File): File =
    val modules = report
      .configuration(Runtime)
      .toVector
      .flatMap(_.modules)
      // Kometa's own modules have no jar here.
      .filter(module => !module.evicted && jars(module).nonEmpty)
      .sortBy(module => coordinates(module.module))
    val libraries = modules.map(library(_, noticesDirectory))
    val problems = libraries.collect:
      case library if library.licenseNames.isEmpty => s"${coordinates(library.module)}: no license in its POM"
      case library if library.licenseText.isEmpty  => s"${coordinates(library.module)}: no license text"
    if problems.nonEmpty then
      sys.error(
        s"Add the texts to $noticesDirectory and to ThirdPartyNotices.upstreamProjects:\n${problems.mkString("\n")}"
      )
    val width = libraries.map(library => coordinates(library.module).length).max
    val listing = libraries.map: library =>
      s"${coordinates(library.module).padTo(width, ' ')}  ${library.licenseNames.mkString(", ")}"
    val sections = libraries
      .groupBy(library => (library.licenseText, library.noticeText))
      .toVector
      .sortBy((_, group) => coordinates(group.head.module))
      .map: (texts, group) =>
        val (licenseText, noticeText) = texts
        (group.map(library => coordinates(library.module)) ++ Seq("", licenseText, noticeText))
          .mkString("\n")
          .trim
    IO.write(
      output,
      (s"Third-party libraries in the Kometa binary\n\n${listing.mkString("\n")}" +: sections)
        .mkString("", s"\n\n$separator\n\n", "\n")
    )
    output
  end write

  private def library(module: ModuleReport, noticesDirectory: File): Library =
    val shippedLicense = jars(module).flatMap(entryTexts(_, licenseEntry.matches))
    val shippedNotice = jars(module).flatMap(entryTexts(_, noticeEntry.matches))
    val upstream = upstreamProject(module.module).map(noticesDirectory / _)
    Library(
      module.module,
      module.licenses.map(_._1),
      if shippedLicense.nonEmpty then shippedLicense.mkString("\n\n") else upstreamText(upstream, "LICENSE"),
      if shippedNotice.nonEmpty then shippedNotice.mkString("\n\n") else upstreamText(upstream, "NOTICE")
    )

  private def jars(module: ModuleReport): Vector[File] =
    module.artifacts.map(_._2).filter(_.getName.endsWith(".jar"))

  private def entryTexts(jar: File, isWanted: String => Boolean): Vector[String] =
    Using.resource(new ZipFile(jar)): zip =>
      zip.entries.asScala
        .filter(entry => isWanted(entry.getName))
        .map(entry => new String(zip.getInputStream(entry).readAllBytes(), UTF_8).trim)
        .toVector

  private def upstreamProject(module: ModuleID): Option[String] =
    val baseName = module.name.replaceFirst("_\\d+(\\.\\d+)?$", "")
    projectByModule.get(s"${module.organization}:$baseName").orElse(projectByModule.get(module.organization))

  private def upstreamText(upstream: Option[File], fileName: String): String =
    upstream.map(_ / fileName).filter(_.exists).fold("")(file => IO.read(file).trim)

  private def coordinates(module: ModuleID): String =
    s"${module.organization}:${module.name}:${module.revision}"
end ThirdPartyNotices
