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
import tastyquery.Symbols.{ ClassSymbol, PackageSymbol, TermOrTypeSymbol, TermSymbol }
import tastyquery.jdk.ClasspathLoaders
import tastyquery.{ SourceLanguage, Trees as QueryTrees }

/** Every member of scala-library and kyo-data, and of scala-library 2.13 and cats-core, prints the same from the tasty
  * module's reader as from tasty-query.
  */
class OracleTest extends Test[Any]:
  /** The oracle's classpath, the jars under test with their tasty-query entries, tasty-query's context, and the
    * language the jars' signatures are read in.
    */
  private final case class Oracle(
      classpath: Chunk[JavaPath],
      jars: Chunk[(JavaPath, ClasspathEntry)],
      context: Context,
      language: SourceLanguage
  )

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
      oracle <- scala3Oracle
      differences <- Sync.defer(declarationDifferences(oracle))
    yield assert(differences.isEmpty, differences.take(200).mkString("\n"))

  "scala-library 2.13 and cats-core print the same as tasty-query reads them" in:
    for
      oracle <- scala213Oracle
      differences <- Sync.defer(declarationDifferences(oracle))
    yield assert(differences.isEmpty, differences.take(200).mkString("\n"))

  "scala-library and kyo-data inherit the members tasty-query sees them inherit" in:
    for
      oracle <- scala3Oracle
      found <- inheritanceDifferences(oracle)
    yield assert(found.isEmpty, report(found))

  "scala-library 2.13 and cats-core inherit the members tasty-query sees them inherit" in:
    for
      oracle <- scala213Oracle
      found <- inheritanceDifferences(oracle)
    yield assert(found.isEmpty, report(found))

  private def scala3Oracle(using Frame, AssertScope): Oracle < Sync =
    oracle("KOMETA_ORACLE_CLASSPATH", Chunk("scala-library", "kyo-data"), SourceLanguage.Scala3)

  private def scala213Oracle(using Frame, AssertScope): Oracle < Sync =
    oracle("KOMETA_ORACLE_SCALA213_CLASSPATH", Chunk("scala-library", "cats-core"), SourceLanguage.Scala2)

  /** The oracle over the classpath in environment variable `name`, for its jars starting with `jarPrefixes`. */
  private def oracle(name: String, jarPrefixes: Chunk[String], language: SourceLanguage)(using
      Frame,
      AssertScope
  ): Oracle < Sync =
    System
      .env[String](name)
      .map: variable =>
        val classpathVariable = variable.getOrElse(fail(s"$name isn't set"))
        val classpath = Chunk.from(classpathVariable.split(File.pathSeparator)).map(Paths.get(_))
        val javaBase = FileSystems.getFileSystem(URI.create("jrt:/")).getPath("modules", "java.base")
        val queryClasspath = ClasspathLoaders.read(javaBase :: classpath.toList)
        val jars = jarPrefixes.map: prefix =>
          val jar = classpath
            .find(_.getFileName.toString.startsWith(prefix))
            .getOrElse(fail(s"no $prefix jar in $classpathVariable"))
          (jar, queryClasspath(classpath.indexOf(jar) + 1))
        Oracle(classpath, jars, Context.initialize(queryClasspath), language)

  private val oracleModule =
    Module(ModuleId("oracle"), ModuleName("oracle"), "oracle", Platform.Jvm, isSbtBuild = false, isTest = true)

  /** How the oracle's classes' inherited members differ between `Members.inherited` and tasty-query. */
  private def inheritanceDifferences(oracle: Oracle)(using Frame, AssertScope): Chunk[Difference] < Sync =
    for
      kometaClasses <- Sync.defer(
        oracle.jars.flatMap((jar, _) => kometaPackages(jar, oracle.language).flatMap(classes)).toMap
      )
      queryClasses <- Sync.defer(
        oracle.jars.flatMap((_, entry) => queryClasses(entry, oracle.language)(using oracle.context)).toMap
      )
      module = ModuleClasspath(oracleModule, Path("unused"), oracle.classpath.map(path => Path(path.toString)))
      owners = Chunk.from((kometaClasses.keySet ++ queryClasses.keySet).toSeq.sorted)
      differences <- Kyo.foreach(owners): owner =>
        inheritedDifferences(owner, kometaClasses.get(owner), queryClasses.get(owner), module, oracle)
    yield differences.flatten

  private def declarationDifferences(oracle: Oracle)(using AssertScope): Chunk[String] =
    given Context = oracle.context
    oracle.jars.flatMap: (jar, entry) =>
      val kometa = kometaPackages(jar, oracle.language).flatMap: found =>
        found.members.flatMap(member => lines(found.name, comparable(oracle.language, found.name, member)))
      if kometa.isEmpty then fail(s"$jar has no definitions")
      differences(jar, kometa, queryLines(entry, oracle.language))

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

  /** The definitions in `jar`'s `.tasty` files, or for Scala 2 in its class files' signatures. */
  private def kometaPackages(jar: JavaPath, language: SourceLanguage)(using AssertScope): Chunk[Package] =
    val extension = if language == SourceLanguage.Scala3 then ".tasty" else ".class"
    Using.resource(ZipFile(jar.toFile)): zip =>
      Chunk
        .from(zip.entries.asScala.filter(_.getName.endsWith(extension)).toSeq)
        .flatMap: entry =>
          val bytes = Span.fromUnsafe(Using.resource(zip.getInputStream(entry))(_.readAllBytes()))
          val read =
            if language == SourceLanguage.Scala3 then Tasty.read(bytes).flatMap(Definitions.read)
            else
              ClassFiles
                .read(bytes)
                .flatMap: file =>
                  if file.kind == ClassKind.Scala2 then PickleDefinitions.read(file) else Right(Chunk.empty)
          read match
            case Right(packages) => packages
            case Left(error)     => fail(s"${entry.getName}: ${error.message}")
  end kometaPackages

  private def queryLines(entry: ClasspathEntry, language: SourceLanguage)(using Context): Chunk[String] =
    Chunk
      .from(summon[Context].findSymbolsByClasspathEntry(entry))
      .distinct
      .filter(_.sourceLanguage == language)
      .flatMap: root =>
        val owner = packageOf(root)
        Try(lines(owner, comparable(language, owner, TastyQueryAdapter.member(root)))) match
          case Success(lines) => lines
          case Failure(error) => Chunk(s"$owner: tasty-query failed on ${root.name}: $error")

  private val primitiveClasses = Set("Boolean", "Byte", "Char", "Double", "Float", "Int", "Long", "Short", "Unit")

  /** A Scala 2 `member` of package `pkg` without what tasty-query doesn't keep: type lambda parameters' variance, the
    * order of a refinement's declarations, and primitive classes' `getClass`. A higher-kinded type's bounds are a
    * lambda around bounds, as the reader decodes them, and applied type lambdas are reduced, which tasty-query's
    * `asSeenFrom` leaves as they are.
    */
  private def comparable(language: SourceLanguage, pkg: String, member: Member): Member =
    def tpe(shown: Type): Type = mapped(shown):
      case Type.Bounds(Type.Lambda(lowParams, low), Type.Lambda(params, high))
          if lowParams.map(_.name) == params.map(_.name) =>
        tpe(Type.Lambda(params, Type.Bounds(low, high)))
      case Type.Bounds(low, Type.Lambda(params, high)) => tpe(Type.Lambda(params, Type.Bounds(low, high)))
      case Type.Lambda(params, result)                 =>
        Type.Lambda(params.map(param => TypeParam(param.name, Set.empty, tpe(param.bounds))), tpe(result))
      case Type.Refined(parent, refinements) =>
        Type.Refined(tpe(parent), refinements.map(mappedMember(_, tpe)).sortBy(_.name.show))
      case applied @ Type.Applied(Type.Lambda(params, _), arguments) if params.size == arguments.size =>
        tpe(reduced(applied))
    if language == SourceLanguage.Scala3 then member
    else
      mappedMember(member, tpe) match
        case cls: Member.Class if pkg == "scala" && primitiveClasses.contains(cls.name.show) =>
          cls.copy(members = cls.members.filterNot(_.name == Name.Simple("getClass")))
        case other => other
  end comparable

  /** `shown` with its type lambdas applied to as many arguments as they take reduced. */
  private def reduced(shown: Type): Type = mapped(shown):
    case Type.Applied(Type.Lambda(params, result), arguments) if params.size == arguments.size =>
      val replaced = params.map(_.name).zip(arguments).toMap
      reduced(mapped(result):
        case Type.TypeRef(Type.NoPrefix, name) if replaced.contains(name) => replaced(name))

  /** `shown` with `rule` applied to it, or where it doesn't apply, to its parts. */
  private def mapped(shown: Type)(rule: PartialFunction[Type, Type]): Type =
    def part(tpe: Type): Type = mapped(tpe)(rule)
    rule.applyOrElse(
      shown,
      {
        case Type.TypeRef(prefix, name)           => Type.TypeRef(part(prefix), name)
        case Type.TermRef(prefix, name)           => Type.TermRef(part(prefix), name)
        case Type.This(cls)                       => Type.This(part(cls))
        case Type.Applied(constructor, arguments) => Type.Applied(part(constructor), arguments.map(part))
        case Type.Bounds(low, high)               => Type.Bounds(part(low), part(high))
        case Type.Lambda(params, result)          =>
          Type.Lambda(params.map(param => param.copy(bounds = part(param.bounds))), part(result))
        case Type.And(left, right)             => Type.And(part(left), part(right))
        case Type.Or(left, right)              => Type.Or(part(left), part(right))
        case Type.ByName(result)               => Type.ByName(part(result))
        case Type.Repeated(element)            => Type.Repeated(part(element))
        case Type.Refined(parent, refinements) => Type.Refined(part(parent), refinements.map(mappedMember(_, part)))
        case other                             => other
      }
    )
  end mapped

  /** `member` with `types` applied to the types it and its members declare. */
  private def mappedMember(member: Member, types: Type => Type): Member =
    def typeParam(param: TypeParam): TypeParam = param.copy(bounds = types(param.bounds))
    member match
      case cls: Member.Class =>
        cls.copy(
          typeParams = cls.typeParams.map(typeParam),
          parents = cls.parents.map(types),
          selfType = cls.selfType.map(types),
          members = cls.members.map(mappedMember(_, types))
        )
      case Member.TypeDef(name, modifiers, rhs, line)      => Member.TypeDef(name, modifiers, types(rhs), line)
      case Member.ValDef(name, modifiers, valueType, line) => Member.ValDef(name, modifiers, types(valueType), line)
      case Member.DefDef(name, modifiers, clauses, result, line) =>
        val mappedClauses = clauses.map:
          case ParamClause.Types(params) => ParamClause.Types(params.map(typeParam))
          case ParamClause.Terms(params) => ParamClause.Terms(params.map(param => param.copy(tpe = types(param.tpe))))
        Member.DefDef(name, modifiers, mappedClauses, types(result), line)
    end match
  end mappedMember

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

  /** `entry`'s classes in `language`, nested ones included, by the owner name [[lines]] gives their members. */
  private def queryClasses(entry: ClasspathEntry, language: SourceLanguage)(using
      Context
  ): Chunk[(String, ClassSymbol)] =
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
        case cls: ClassSymbol if cls.sourceLanguage == language =>
          within(s"${packageOf(cls)}.${TastyQueryAdapter.name(cls.name).show}", cls)
        case _ => Chunk.empty
  end queryClasses

  private def inheritedDifferences(
      owner: String,
      kometa: Option[Member.Class],
      query: Option[ClassSymbol],
      module: ModuleClasspath,
      oracle: Oracle
  )(using Frame): Chunk[Difference] < Sync =
    given Context = oracle.context
    (kometa, query) match
      case (Some(kometaClass), Some(queryClass)) =>
        for
          kometaListing <- kometaEntries(kometaClass, ancestorName(queryClass), module, oracle.language)
          queryListing <- Sync.defer(queryEntries(queryClass, oracle.language))
          unordered <- Sync.defer(scala2Ancestors(queryClass))
          unseen <- Sync.defer(unseenAncestors(queryClass))
        yield
          def compared(listing: Either[String, Chunk[Entry]]): Either[String, Chunk[Entry]] =
            listing.map(_.filterNot(entry => unseen.contains(entry.ancestor) || isUnaliased(owner, entry)))
          listingDifferences(owner, compared(kometaListing), compared(queryListing), unordered)
      case (Some(_), _) => Chunk(Difference("owner only in kometa", owner))
      case _            => Chunk(Difference("owner only in tasty-query", owner))
  end inheritedDifferences

  /** What `cls`, with full name `name`, inherits as `Members.inherited` lists it. */
  private def kometaEntries(cls: Member.Class, name: String, module: ModuleClasspath, language: SourceLanguage)(using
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
                members.map: member =>
                  Entry.Declared(parent, member.name.show, Printer.member(comparable(language, "", member)))
              case Inherited.NotRead(parent) => Chunk(Entry.NotRead(parent))),
          error => Left(error.toString),
          throwable => Left(throwable.toString)
        )

  /** What `cls` inherits as tasty-query sees it, with `Members.inherited`'s filters: its linearization's ancestors that
    * `Members.inherited` reaches, and their members that no nearer class's match.
    */
  private def queryEntries(cls: ClassSymbol, language: SourceLanguage)(using Context): Either[String, Chunk[Entry]] =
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
                nearer.forall(near => !isMatchedIn(near, symbol, cls)) &&
                // tasty-query drops primitive classes' own `getClass` from pickles, which hides `AnyVal`'s.
                !(cls.isPrimitiveValueClass && symbol.name.toString == "getClass")
            .map: symbol =>
              val seen = TastyQueryAdapter.seenFrom(symbol, cls)
              Entry.Declared(name, seen.name.show, Printer.member(comparable(language, "", seen)))
    .toEither.left.map(_.toString)

  /** Whether `near` declares a member matching `symbol` as `site` sees them; a Scala 2 term seen through an applied
    * type lambda also by its erased parameters, as tasty-query doesn't reduce the lambda to match it.
    */
  private def isMatchedIn(near: ClassSymbol, symbol: TermOrTypeSymbol, site: ClassSymbol)(using Context): Boolean =
    symbol.matchingSymbol(near, site).nonEmpty || (symbol match
      case term: TermSymbol if term.sourceLanguage == SourceLanguage.Scala2 && isSeenThroughLambda(term, site) =>
        near
          .getAllOverloadedDecls(term.name)
          .exists(candidate => !candidate.isPrivate && candidate.signature.paramsSig == term.signature.paramsSig)
      case _ => false)

  private def isSeenThroughLambda(term: TermSymbol, site: ClassSymbol)(using Context): Boolean =
    val seen = TastyQueryAdapter.seenFrom(term, site)
    mappedMember(seen, reduced) != seen

  /** `cls`'s ancestors tasty-query finds no base type for, e.g. through a parent given a Scala 2 eta-expanded type
    * constructor, so it sees their members with their own type parameters.
    */
  private def unseenAncestors(cls: ClassSymbol)(using Context): Set[String] =
    cls.linearization.tail.filter(cls.thisType.baseType(_).isEmpty).map(ancestorName).toSet

  /** Members `Members.inherited` lists though a nearer class overrides them through a type alias, as it doesn't
    * dealias, e.g. `K[B]` for `Kleisli[F, A, B]`: by owner, ancestor and name.
    */
  private val unaliased = Set(
    ("cats.data.KleisliApplicativeError", "cats.ApplicativeError", "handleErrorWith"),
    ("cats.data.KleisliMonadError", "cats.ApplicativeError", "handleErrorWith"),
    ("cats.data.RWSTAlternative", "cats.Apply", "ap"),
    ("cats.data.RWSTAlternative1", "cats.Apply", "ap"),
    ("cats.data.RWSTMonad", "cats.FlatMap", "flatMap"),
    ("cats.data.RWSTMonad", "cats.FlatMap", "tailRecM"),
    ("cats.data.RWSTMonadError", "cats.ApplicativeError", "handleErrorWith"),
    ("cats.data.RWSTMonadError", "cats.FlatMap", "flatMap"),
    ("cats.data.RWSTMonadError", "cats.FlatMap", "tailRecM")
  )

  private def isUnaliased(owner: String, entry: Entry): Boolean = entry match
    case Entry.Declared(ancestor, name, _) => unaliased.contains((owner, ancestor, name))
    case Entry.NotRead(_)                  => false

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
          val read = parent.sourceLanguage != SourceLanguage.Java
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

  /** `cls`'s members in the order its file has them, its parameters first; a Scala 2 class's in no order. */
  private def body(cls: ClassSymbol)(using Context): Chunk[TermOrTypeSymbol] =
    if cls.sourceLanguage == SourceLanguage.Scala2 then Chunk.from(TastyQueryAdapter.declarations(cls))
    else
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
      query: Either[String, Chunk[Entry]],
      unordered: Set[String]
  ): Chunk[Difference] =
    (kometa, query) match
      case (Left(error), _)                            => Chunk(Difference("kometa failed", s"$owner | $error"))
      case (_, Left(error))                            => Chunk(Difference("tasty-query failed", s"$owner | $error"))
      case (Right(kometaEntries), Right(queryEntries)) =>
        val ancestors = (kometaEntries ++ queryEntries).map(_.ancestor).distinct
        ancestors.flatMap(ancestorDifferences(owner, _, kometaEntries, queryEntries)) ++
          orderDifference(owner, sorted(kometaEntries, unordered), sorted(queryEntries, unordered))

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

  /** `cls`'s Scala 2 ancestors, whose members tasty-query keeps in no order. */
  private def scala2Ancestors(cls: ClassSymbol)(using Context): Set[String] =
    cls.linearization.filter(_.sourceLanguage == SourceLanguage.Scala2).map(ancestorName).toSet

  /** `entries`' lines, those of each ancestor in `unordered` sorted. */
  private def sorted(entries: Chunk[Entry], unordered: Set[String]): Chunk[String] =
    val ancestors = entries.map(_.ancestor).distinct
    ancestors.flatMap: ancestor =>
      val lines = entries.filter(_.ancestor == ancestor).map(_.line)
      if unordered.contains(ancestor) then lines.sorted else lines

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
