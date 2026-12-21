package kometa.tasty

import java.io.File
import java.net.URI
import java.nio.file.{ FileSystems, Path as JavaPath, Paths }
import java.util.zip.ZipFile
import kometa.domain.{ Module, ModuleClasspath, ModuleId, ModuleName, Platform }
import kometa.tasty.domain.*
import kyo.*
import kyo.test.*
import scala.jdk.CollectionConverters.*
import scala.util.{ Failure, Success, Try, Using }
import tastyquery.Classpaths.ClasspathEntry
import tastyquery.Contexts.Context
import tastyquery.Symbols.{ ClassSymbol, PackageSymbol, TermOrTypeSymbol }
import tastyquery.jdk.ClasspathLoaders
import tastyquery.{ SourceLanguage, Trees as QueryTrees }

/** Every member of scala-library and kyo-data prints the same from the tasty module's reader as from tasty-query. */
class OracleTest extends Test[Any]:
  private val jarPrefixes = Chunk("scala-library", "kyo-data")

  /** The oracle's classpath, the jars under test with their tasty-query entries, and tasty-query's context. */
  private final case class Oracle(classpath: Chunk[JavaPath], jars: Chunk[(JavaPath, ClasspathEntry)], context: Context)

  /** An inherited member, or an ancestor that isn't read, as one side lists it. */
  private enum Entry derives CanEqual:
    def ancestor: String

    case Declared(ancestor: String, name: String, declaration: String)
    case NotRead(ancestor: String)

    def line: String = this match
      case Declared(ancestor, _, declaration) => s"$ancestor | $declaration"
      case NotRead(ancestor)                  => s"$ancestor | not read"

  private final case class Difference(kind: String, line: String)

  "scala-library and kyo-data print the same as tasty-query reads them" in:
    for
      oracle <- oracle
      differences <- Sync.defer(declarationDifferences(oracle))
    yield assert(differences.isEmpty, differences.take(200).mkString("\n"))

  "scala-library and kyo-data inherit the members tasty-query sees them inherit" in:
    for
      oracle <- oracle
      kometaClasses <- Sync.defer(oracle.jars.flatMap((jar, _) => kometaPackages(jar).flatMap(classes)).toMap)
      queryClasses <- Sync.defer(oracle.jars.flatMap((_, entry) => queryClasses(entry)(using oracle.context)).toMap)
      module = ModuleClasspath(oracleModule, Path("unused"), oracle.classpath.map(path => Path(path.toString)))
      owners = Chunk.from((kometaClasses.keySet ++ queryClasses.keySet).toSeq.sorted)
      differences <- Kyo.foreach(owners): owner =>
        inheritedDifferences(owner, kometaClasses.get(owner), queryClasses.get(owner), module, oracle.context)
    yield
      val found = differences.flatten
      assert(found.isEmpty, report(found))

  private def oracle(using Frame, AssertScope): Oracle < Sync =
    System
      .env[String]("KOMETA_ORACLE_CLASSPATH")
      .map: variable =>
        val classpathVariable = variable.getOrElse(fail("KOMETA_ORACLE_CLASSPATH isn't set"))
        val classpath = Chunk.from(classpathVariable.split(File.pathSeparator)).map(Paths.get(_))
        val javaBase = FileSystems.getFileSystem(URI.create("jrt:/")).getPath("modules", "java.base")
        val queryClasspath = ClasspathLoaders.read(javaBase :: classpath.toList)
        val jars = jarPrefixes.map: prefix =>
          val jar = classpath
            .find(_.getFileName.toString.startsWith(prefix))
            .getOrElse(fail(s"no $prefix jar in $classpathVariable"))
          (jar, queryClasspath(classpath.indexOf(jar) + 1))
        Oracle(classpath, jars, Context.initialize(queryClasspath))

  private val oracleModule =
    Module(ModuleId("oracle"), ModuleName("oracle"), "oracle", Platform.Jvm, isSbtBuild = false, isTest = true)

  private def declarationDifferences(oracle: Oracle)(using AssertScope): Chunk[String] =
    given Context = oracle.context
    oracle.jars.flatMap: (jar, entry) =>
      val kometa = kometaPackages(jar).flatMap(found => found.members.flatMap(lines(found.name, _)))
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

  private def kometaPackages(jar: JavaPath)(using AssertScope): Chunk[Package] =
    Using.resource(ZipFile(jar.toFile)): zip =>
      Chunk
        .from(zip.entries.asScala.filter(_.getName.endsWith(".tasty")).toSeq)
        .flatMap: entry =>
          val bytes = Using.resource(zip.getInputStream(entry))(_.readAllBytes())
          Tasty.read(Span.fromUnsafe(bytes)).flatMap(Definitions.read) match
            case Right(packages) => packages
            case Left(error)     => fail(s"${entry.getName}: ${error.message}")

  private def queryLines(entry: ClasspathEntry)(using Context): Chunk[String] =
    Chunk
      .from(summon[Context].findSymbolsByClasspathEntry(entry))
      .distinct
      .filter(_.sourceLanguage == SourceLanguage.Scala3)
      .flatMap: root =>
        val owner = packageOf(root)
        Try(lines(owner, TastyQueryAdapter.member(root))) match
          case Success(lines) => lines
          case Failure(error) => Chunk(s"$owner: tasty-query failed on ${root.name}: $error")

  private def packageOf(root: TermOrTypeSymbol): String = root.owner match
    case pkg: PackageSymbol => TastyQueryAdapter.packageName(pkg.fullName).show
    case other              => other.toString

  /** `member` and, for a class, its self type and members, each as `owner: declaration`. */
  private def lines(owner: String, member: Member): Chunk[String] = member match
    case cls: Member.Class =>
      val selfType = cls.selfType.map(self => s" self: ${Printer.tpe(self)}").getOrElse("")
      s"$owner: ${Printer.member(cls)}$selfType" +: cls.members.flatMap(lines(s"$owner.${cls.name.show}", _))
    case other => Chunk(s"$owner: ${Printer.member(other)}")

  /** `pkg`'s classes, nested ones included, by the owner name [[lines]] gives their members. */
  private def classes(pkg: Package): Chunk[(String, Member.Class)] =
    def within(owner: String, member: Member): Chunk[(String, Member.Class)] = member match
      case cls: Member.Class =>
        val name = s"$owner.${cls.name.show}"
        (name -> cls) +: cls.members.flatMap(within(name, _))
      case _ => Chunk.empty
    pkg.members.flatMap(within(pkg.name, _))

  /** `entry`'s Scala 3 classes, nested ones included, by the owner name [[lines]] gives their members. */
  private def queryClasses(entry: ClasspathEntry)(using Context): Chunk[(String, ClassSymbol)] =
    def within(name: String, cls: ClassSymbol): Chunk[(String, ClassSymbol)] =
      (name -> cls) +: Chunk
        .from(cls.declarations)
        .flatMap:
          case inner: ClassSymbol => within(s"$name.${TastyQueryAdapter.name(inner.name).show}", inner)
          case _                  => Chunk.empty
    Chunk
      .from(summon[Context].findSymbolsByClasspathEntry(entry))
      .distinct
      .flatMap:
        case cls: ClassSymbol if cls.sourceLanguage == SourceLanguage.Scala3 =>
          within(s"${packageOf(cls)}.${TastyQueryAdapter.name(cls.name).show}", cls)
        case _ => Chunk.empty

  private def inheritedDifferences(
      owner: String,
      kometa: Option[Member.Class],
      query: Option[ClassSymbol],
      module: ModuleClasspath,
      context: Context
  )(using Frame): Chunk[Difference] < Sync =
    (kometa, query) match
      case (Some(kometaClass), Some(queryClass)) =>
        for
          kometaListing <- kometaEntries(kometaClass, ancestorName(queryClass), module)
          queryListing <- Sync.defer(queryEntries(queryClass)(using context))
        yield listingDifferences(owner, kometaListing, queryListing)
      case (Some(_), _) => Chunk(Difference("owner only in kometa", owner))
      case _            => Chunk(Difference("owner only in tasty-query", owner))

  /** What `cls`, with full name `name`, inherits as `Members.inherited` lists it. */
  private def kometaEntries(cls: Member.Class, name: String, module: ModuleClasspath)(using
      Frame
  ): Either[String, Chunk[Entry]] < Sync =
    Abort
      .run(
        Members
          .inherited(Owner(cls, Chunk.empty, Chunk.empty), name, module, limit = Int.MaxValue, includeHidden = false)
      )
      .map: result =>
        result.fold(
          inherited =>
            Right(inherited.flatMap:
              case Inherited.From(parent, _, _, members, _) =>
                members.map(member => Entry.Declared(parent, member.name.show, Printer.member(member)))
              case Inherited.NotRead(parent) => Chunk(Entry.NotRead(parent))),
          error => Left(error.toString),
          throwable => Left(throwable.toString)
        )

  /** What `cls` inherits as tasty-query sees it, with `Members.inherited`'s filters: its linearization's ancestors that
    * `Members.inherited` reaches, and their members that no nearer class's match.
    */
  private def queryEntries(cls: ClassSymbol)(using Context): Either[String, Chunk[Entry]] =
    Try:
      val reached = this.reached(cls)
      val linearization = Chunk.from(linearized(cls, reached)).filter(reached.contains)
      linearization.zipWithIndex.flatMap: (ancestor, index) =>
        val name = ancestorName(ancestor)
        if !reached(ancestor) then Chunk(Entry.NotRead(name))
        else
          val nearer = cls +: linearization.take(index).filter(reached)
          body(ancestor)
            .filter: symbol =>
              Members.isShown(TastyQueryAdapter.member(symbol), includeHidden = false) &&
                nearer.forall(near => symbol.matchingSymbol(near, cls).isEmpty)
            .map: symbol =>
              val seen = TastyQueryAdapter.seenFrom(symbol, cls)
              Entry.Declared(name, seen.name.show, Printer.member(seen))
    .toEither.left.map(_.toString)

  /** `cls`'s ancestors `Members.inherited` reaches, each with whether it's read: parents of read ones, except filtered
    * ones.
    */
  private def reached(cls: ClassSymbol)(using Context): Map[ClassSymbol, Boolean] =
    def visit(pending: List[ClassSymbol], reached: Map[ClassSymbol, Boolean]): Map[ClassSymbol, Boolean] =
      pending match
        case Nil                                                                                        => reached
        case parent :: rest if reached.contains(parent) || Members.filteredOwners(ancestorName(parent)) =>
          visit(rest, reached)
        case parent :: rest =>
          val read = parent.sourceLanguage == SourceLanguage.Scala3
          visit((if read then parent.parentClasses else Nil) ++ rest, reached.updated(parent, read))
    visit(cls.parentClasses, Map.empty)

  /** `cls`'s linearization without it; when an ancestor isn't read, as `Members.inherited` merges it, without that
    * ancestor's ancestors.
    */
  private def linearized(cls: ClassSymbol, reached: Map[ClassSymbol, Boolean])(using Context): List[ClassSymbol] =
    def of(ancestor: ClassSymbol): List[ClassSymbol] =
      if reached.getOrElse(ancestor, false) then ancestor :: merged(ancestor.parentClasses) else List(ancestor)
    def merged(parents: List[ClassSymbol]): List[ClassSymbol] =
      parents.foldLeft(List.empty[ClassSymbol])((earlier, parent) => of(parent).filterNot(earlier.contains) ::: earlier)
    if reached.values.forall(identity) then cls.linearization.tail else merged(cls.parentClasses)

  /** `cls`'s members in the order its file has them, its parameters first. */
  private def body(cls: ClassSymbol): Chunk[TermOrTypeSymbol] =
    Chunk
      .from(cls.tree.toList.flatMap(_.rhs.body))
      .collect:
        case definition: QueryTrees.ValDef     => definition.symbol
        case definition: QueryTrees.DefDef     => definition.symbol
        case definition: QueryTrees.ClassDef   => definition.symbol
        case definition: QueryTrees.TypeMember => definition.symbol

  /** As `Members.inherited` names an ancestor, e.g. `scala.collection.immutable.Map.Map1`. */
  private def ancestorName(cls: ClassSymbol): String =
    val simple = TastyQueryAdapter.name(cls.name) match
      case Name.ObjectClass(underlying) => underlying.show
      case other                        => other.show
    cls.owner match
      case outer: ClassSymbol => s"${ancestorName(outer)}.$simple"
      case pkg: PackageSymbol =>
        val prefix = TastyQueryAdapter.packageName(pkg.fullName).show
        if prefix == "_root_" || prefix == "<empty>" then simple else s"$prefix.$simple"
      case _ => simple

  /** The ancestors one side lists as not read and the other doesn't, those only one side lists members of, their
    * members only one side lists, and the first line the shared ones are in a different order at.
    */
  private def listingDifferences(
      owner: String,
      kometa: Either[String, Chunk[Entry]],
      query: Either[String, Chunk[Entry]]
  ): Chunk[Difference] =
    (kometa, query) match
      case (Left(error), _)                            => Chunk(Difference("kometa failed", s"$owner | $error"))
      case (_, Left(error))                            => Chunk(Difference("tasty-query failed", s"$owner | $error"))
      case (Right(kometaEntries), Right(queryEntries)) =>
        val ancestors = (kometaEntries ++ queryEntries).map(_.ancestor).distinct
        ancestors.flatMap(ancestorDifferences(owner, _, kometaEntries, queryEntries)) ++
          orderDifference(owner, kometaEntries.map(_.line), queryEntries.map(_.line))

  private def ancestorDifferences(
      owner: String,
      ancestor: String,
      kometa: Chunk[Entry],
      query: Chunk[Entry]
  ): Chunk[Difference] =
    def notRead(entries: Chunk[Entry]): Boolean = entries.contains(Entry.NotRead(ancestor))
    def declared(entries: Chunk[Entry]): Chunk[Entry.Declared] =
      entries.collect { case entry: Entry.Declared if entry.ancestor == ancestor => entry }
    val kometaDeclared = declared(kometa)
    val queryDeclared = declared(query)
    if notRead(kometa) && !notRead(query) then Chunk(Difference("not read only in kometa", s"$owner | $ancestor"))
    else if notRead(query) && !notRead(kometa) then
      Chunk(Difference("not read only in tasty-query", s"$owner | $ancestor"))
    else if kometaDeclared.isEmpty && queryDeclared.nonEmpty then
      Chunk(Difference("ancestor only in tasty-query", s"$owner | $ancestor | ${queryDeclared.size} members"))
    else if queryDeclared.isEmpty && kometaDeclared.nonEmpty then
      Chunk(Difference("ancestor only in kometa", s"$owner | $ancestor | ${kometaDeclared.size} members"))
    else
      (kometaDeclared ++ queryDeclared)
        .map(_.name)
        .distinct
        .flatMap: name =>
          val kometaDeclarations = kometaDeclared.filter(_.name == name).map(_.declaration)
          val queryDeclarations = queryDeclared.filter(_.name == name).map(_.declaration)
          val onlyKometa = kometaDeclarations.diff(queryDeclarations)
          val onlyQuery = queryDeclarations.diff(kometaDeclarations)
          val paired = onlyKometa.size.min(onlyQuery.size)
          val signatures = onlyKometa
            .zip(onlyQuery)
            .map((kometaDeclaration, queryDeclaration) =>
              Difference("signature", s"$owner | $ancestor | $kometaDeclaration | tasty-query: $queryDeclaration")
            )
          signatures ++
            onlyKometa.drop(paired).map(line => Difference("member only in kometa", s"$owner | $ancestor | $line")) ++
            onlyQuery.drop(paired).map(line => Difference("member only in tasty-query", s"$owner | $ancestor | $line"))
    end if
  end ancestorDifferences

  private def orderDifference(owner: String, kometa: Chunk[String], query: Chunk[String]): Chunk[Difference] =
    val shared = kometa.intersect(query).toSet
    val kometaShared = kometa.filter(shared.contains)
    val queryShared = query.filter(shared.contains)
    if kometaShared == queryShared then Chunk.empty
    else
      val index = kometaShared.indices.find(index => !queryShared.lift(index).contains(kometaShared(index)))
      val at = index.getOrElse(kometaShared.size)
      def lineAt(lines: Chunk[String]): String = lines.lift(at).getOrElse("(end)")
      Chunk(Difference("order", s"$owner | ${lineAt(kometaShared)} | tasty-query: ${lineAt(queryShared)}"))

  /** The count of each kind of difference, then the first 200. */
  private def report(differences: Chunk[Difference]): String =
    val counts = differences
      .groupMapReduce(_.kind)(_ => 1)(_ + _)
      .toSeq
      .sortBy((kind, count) => (-count, kind))
      .map((kind, count) => s"$count $kind")
    (counts ++ differences.take(200).map(difference => s"${difference.kind}: ${difference.line}")).mkString("\n")
end OracleTest
