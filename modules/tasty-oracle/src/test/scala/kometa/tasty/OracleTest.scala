package kometa.tasty

import java.io.File
import java.net.URI
import java.nio.file.{ FileSystems, Path as JavaPath, Paths }
import java.util.zip.ZipFile
import kometa.tasty.domain.*
import kyo.*
import kyo.test.*
import scala.jdk.CollectionConverters.*
import scala.util.{ Failure, Success, Try, Using }
import tastyquery.Classpaths.ClasspathEntry
import tastyquery.Contexts.Context
import tastyquery.SourceLanguage
import tastyquery.Symbols.PackageSymbol
import tastyquery.jdk.ClasspathLoaders

/** Every member of scala-library and kyo-data prints the same from the tasty module's reader as from tasty-query. */
class OracleTest extends Test[Any]:
  private val jarPrefixes = Chunk("scala-library", "kyo-data")

  "scala-library and kyo-data print the same as tasty-query reads them" in:
    for
      variable <- System.env[String]("KOMETA_ORACLE_CLASSPATH")
      differences <- Sync.defer(compare(variable.getOrElse(fail("KOMETA_ORACLE_CLASSPATH isn't set"))))
    yield assert(differences.isEmpty, differences.take(200).mkString("\n"))

  private def compare(classpathVariable: String)(using AssertScope): Chunk[String] =
    val classpath = Chunk.from(classpathVariable.split(File.pathSeparator)).map(Paths.get(_))
    val jars = jarPrefixes.map: prefix =>
      classpath.find(_.getFileName.toString.startsWith(prefix)).getOrElse(fail(s"no $prefix jar in $classpathVariable"))
    val javaBase = FileSystems.getFileSystem(URI.create("jrt:/")).getPath("modules", "java.base")
    val queryClasspath = ClasspathLoaders.read(javaBase :: classpath.toList)
    given Context = Context.initialize(queryClasspath)
    jars.flatMap: jar =>
      val entry = queryClasspath(classpath.indexOf(jar) + 1)
      val kometa = kometaLines(jar)
      if kometa.isEmpty then fail(s"$jar has no definitions")
      differences(jar, kometa, queryLines(entry))

  /** Lines one side has more often than the other, sorted so each owner's lines are together. */
  private def differences(jar: JavaPath, kometa: Chunk[String], query: Chunk[String]): Chunk[String] =
    def counts(lines: Chunk[String]): Map[String, Int] = lines.groupMapReduce(identity)(_ => 1)(_ + _)
    val kometaCounts = counts(kometa)
    val queryCounts = counts(query)
    val lines = (kometaCounts.keySet ++ queryCounts.keySet).toSeq.sorted.flatMap: line =>
      val surplus = kometaCounts.getOrElse(line, 0) - queryCounts.getOrElse(line, 0)
      if surplus > 0 then Seq(s"  kometa      $line")
      else if surplus < 0 then Seq(s"  tasty-query $line")
      else Seq.empty
    if lines.isEmpty then Chunk.empty
    else Chunk(s"${jar.getFileName}: ${lines.size} differences (of ${kometa.size} and ${query.size} lines)") ++ lines

  private def kometaLines(jar: JavaPath)(using AssertScope): Chunk[String] =
    Using.resource(ZipFile(jar.toFile)): zip =>
      Chunk
        .from(zip.entries.asScala.filter(_.getName.endsWith(".tasty")).toSeq)
        .flatMap: entry =>
          val bytes = Using.resource(zip.getInputStream(entry))(_.readAllBytes())
          val packages = Tasty.read(Span.fromUnsafe(bytes)).flatMap(Definitions.read) match
            case Right(packages) => packages
            case Left(error)     => fail(s"${entry.getName}: ${error.message}")
          packages.flatMap(found => found.members.flatMap(lines(found.name, _)))

  private def queryLines(entry: ClasspathEntry)(using Context): Chunk[String] =
    val roots = Chunk.from(summon[Context].findSymbolsByClasspathEntry(entry)).distinct
    roots
      .filter(_.sourceLanguage == SourceLanguage.Scala3)
      .flatMap: root =>
        val owner = root.owner match
          case pkg: PackageSymbol => TastyQueryAdapter.packageName(pkg.fullName).show
          case other              => other.toString
        Try(lines(owner, TastyQueryAdapter.member(root))) match
          case Success(lines) => lines
          case Failure(error) => Chunk(s"$owner: tasty-query failed on ${root.name}: $error")

  /** `member` and, for a class, its members, each as `owner: declaration`. */
  private def lines(owner: String, member: Member): Chunk[String] = member match
    case cls: Member.Class =>
      s"$owner: ${Printer.member(cls)}" +: cls.members.flatMap(lines(s"$owner.${cls.name.show}", _))
    case other => Chunk(s"$owner: ${Printer.member(other)}")
end OracleTest
