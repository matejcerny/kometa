package kometa.tasty

import java.util.zip.ZipFile
import kometa.domain.ParseError
import kometa.tasty.domain.*
import kyo.*
import kyo.test.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

class DefinitionsTest extends Test[Any]:
  "Definition's members print with their types" in:
    for
      classes <- testPath("KOMETA_CORE_CLASSES")
      file <- Tasty.read(classes, "kometa/domain/Definition.tasty")
    yield
      val packages = decode(file)
      val definition = classIn(packages, "kometa.domain", Name.Simple("Definition"))
      val companion = classIn(packages, "kometa.domain", Name.ObjectClass(Name.Simple("Definition")))
      val members = definition.members.map(Printer.member)
      val parameters =
        "(name: DefinitionName, kind: Kind, location: Location, line: SourceLine, lines: LineRange, signature: Signature)"
      val expected = Chunk(
        "val name: DefinitionName",
        "val signature: Signature",
        s"def this$parameters",
        "def copy(name: DefinitionName = ..., kind: Kind = ..., location: Location = ..., line: SourceLine = ..., " +
          "lines: LineRange = ..., signature: Signature = ...): Definition",
        "def copy$default$1: DefinitionName",
        "override def equals(x$0: Any): Boolean",
        "def _6: Signature"
      )
      assert(Printer.member(definition) == "final case class Definition extends Object, Product, Serializable")
      assert(definition.modifiers == Set(Modifier.Final, Modifier.Case), definition.modifiers.toString)
      assert(expected.forall(members.contains), members.mkString("\n"))
      assert(!members.exists(_.contains("?")), members.mkString("\n"))
      assert(Printer.member(companion) == "object Definition extends AnyRef, Product")
      assert(companion.members.map(Printer.member).contains(s"def apply$parameters: Definition"))

  "kyo.Chunk's members print with their types" in:
    for
      jar <- testPath("KOMETA_KYO_DATA_JAR")
      file <- Tasty.read(jar, "kyo/Chunk.tasty")
    yield
      val packages = decode(file)
      val chunk = classIn(packages, "kyo", Name.Simple("Chunk"))
      val companion = classIn(packages, "kyo", Name.ObjectClass(Name.Simple("Chunk")))
      val members = chunk.members.map(Printer.member)
      val companionMembers = companion.members.map(Printer.member)
      val expected = Chunk(
        "final def headMaybe: Maybe[A]",
        "final def append[B >: A](b: B): Chunk[B]",
        "final def changes(using CanEqual[A, A]): Chunk[A]",
        "final def changes[B >: A](first: Maybe[B])(using CanEqual[B, B]): Chunk[B]",
        "final def flattenChunk[B](using ev: A <:< Chunk[B]): Chunk[B]",
        "override def map[B](f: A => B): Chunk[B]",
        "override def foldLeft[B](z: B)(op: (B, A) => B): B",
        "final def copyTo[B >: A](array: Array[B], start: Int): Unit",
        "final def copyTo[B >: A](array: Array[B], start: Int, elements: Int): Unit",
        "private final def toArrayInternal[B >: A]: Array[B]"
      )
      val expectedInCompanion = Chunk(
        "sealed abstract class Indexed[A] extends Chunk[A]",
        "def empty[A]: Chunk[A]",
        "def from[A](source: Maybe[A]): Chunk[A]"
      )
      assert(Printer.member(chunk).startsWith("sealed abstract class Chunk[+A] extends Object, Seq[A], "))
      assert(expected.forall(members.contains), members.mkString("\n"))
      assert(expectedInCompanion.forall(companionMembers.contains), companionMembers.mkString("\n"))

  "a class's self type reads, its own type for `self =>` and for an object" in:
    for
      library <- testPath("KOMETA_SCALA_LIBRARY_JAR")
      defaults <- Tasty.read(library, "scala/collection/SortedMapFactoryDefaults.tasty")
      range <- Tasty.read(library, "scala/collection/immutable/Range.tasty")
    yield
      val rangePackages = decode(range)
      val rangeObject = classIn(rangePackages, "scala.collection.immutable", Name.ObjectClass(Name.Simple("Range")))
      def selfType(cls: Member.Class): Maybe[String] = cls.selfType.map(Printer.tpe)
      val declared = selfType(classIn(decode(defaults), "scala.collection", Name.Simple("SortedMapFactoryDefaults")))
      val nested = rangeObject.members.collect { case cls: Member.Class => cls.name.show -> selfType(cls) }.toMap
      assert(declared == Present("IterableOps[(K, V), WithFilterCC, CC[K, V]]"), declared.toString)
      assert(selfType(classIn(rangePackages, "scala.collection.immutable", Name.Simple("Range"))) == Present("Range"))
      assert(selfType(rangeObject) == Present("Range.type"))
      assert(nested.get("Int$").contains(Present("Int.type")), nested.toString)
      assert(nested.get("Inclusive").contains(Absent), nested.toString)

  "a method's parameter clauses and modifiers read, and its body is skipped" in:
    val typeParam = node(Tag.TYPEPARAM, Seq(nat(Names.A)), node(Tag.TYPEBOUNDStpt, int, int))
    val longConstant = Seq(Tag.LONGconst) ++ Seq.fill(8)(0x7f) :+ 0xff
    val annotation = node(Tag.ANNOTATION, int, Seq(Tag.UNITconst))
    val method = node(
      Tag.DEFDEF,
      Seq(nat(Names.f)),
      typeParam,
      node(Tag.PARAM, Seq(nat(Names.x)), int),
      Seq(Tag.SPLITCLAUSE),
      node(Tag.PARAM, Seq(nat(Names.y), Tag.TYPEREFdirect, nat(7))),
      Seq(Tag.EMPTYCLAUSE),
      int,
      longConstant,
      Seq(Tag.FINAL),
      annotation,
      Seq(Tag.PRIVATEqualified) ++ int
    )
    val read = members(inPackage(method))
    assert(read.map(_.map(Printer.member)) == Right(Chunk("private final def f[A >: Int <: Int](x: Int)(y: A)(): Int")))
    assert(
      read.map(_.map(_.modifiers)) == Right(Chunk(Set(Modifier.Private, Modifier.Qualified, Modifier.Final))),
      read.toString
    )

  "an unknown tag reads as `?` by its category, and what follows it still reads" in:
    val ast = inPackage(
      node(Tag.VALDEF, Seq(nat(Names.a), 88, nat(3), Tag.LAZY)),
      node(Tag.VALDEF, Seq(nat(Names.b), 108), int),
      node(Tag.VALDEF, Seq(nat(Names.c), 125, nat(1)), int),
      node(Tag.VALDEF, Seq(nat(Names.d)), node(250, Seq(1, 2, 3))),
      node(Tag.VALDEF, Seq(nat(Names.e)), int, Seq(59, Tag.LAZY))
    )
    val read = members(ast).map(_.map(Printer.member))
    assert(read == Right(Chunk("lazy val a: ?", "val b: ?", "val c: ?", "val d: ?", "lazy val e: Int")), read.toString)

  "a shared type reads from its address, and a cycle reads as `?`" in:
    val ast = inPackage(
      node(Tag.VALDEF, Seq(nat(Names.a)), int),
      node(Tag.VALDEF, Seq(nat(Names.b), Tag.SHAREDtype, nat(7))),
      node(Tag.VALDEF, Seq(nat(Names.c), Tag.SHAREDtype, nat(19)))
    )
    val read = members(ast).map(_.map(Printer.member))
    assert(read == Right(Chunk("val a: Int", "val b: Int", "val c: ?")), read.toString)

  "a truncated ASTs section, or none, fails" in:
    val truncated = members(inPackage(node(Tag.VALDEF, Seq(nat(Names.a)), int)).dropRight(1))
    val withoutAsts = Definitions.read(TastyFile(TastyHeader(28, 9, 0, "Test"), names, Chunk.empty))
    assert(truncated == Left(ParseError("byte 2: length 9 runs past the end")), truncated.toString)
    assert(withoutAsts == Left(ParseError("no ASTs section")), withoutAsts.toString)

  "scala-library's literal, repeated, refined, match and lambda types print in full" in:
    val expected = Chunk(
      "scala/Array.tasty" -> "def apply[T](xs: T*)(using ClassTag[T]): Array[T]",
      "scala/StringContext.tasty" -> "def this(parts: String*)",
      "scala/StringContext.tasty" -> "val parts: Seq[String]",
      "scala/Char.tasty" -> "final val MinValue: '\\u0000'",
      "scala/Long.tasty" -> "final val MaxValue: 9223372036854775807L",
      "scala/Predef.tasty" -> "infix type is[A <: AnyKind, B <: Any { type Self <: AnyKind }] = B { type Self = A }",
      "scala/Tuple.tasty" ->
        "type Append[X <: Tuple, Y] = X match { case EmptyTuple => Y *: EmptyTuple; case x *: xs => x *: Append[xs, Y] }",
      "scala/Tuple.tasty" ->
        "inline def map[F[_]](f: [t] => t => F[t]): Map[Tuple.this.type, F]",
      "scala/collection/generic/IsMap.tasty" ->
        ("implicit def mapOpsIsMap[CC0[X, Y] <: MapOps[X, Y, Tupled[Iterable]#Ap, CC0[X, Y]], K0, V0]: " +
          "IsMap[CC0[K0, V0]] { type K = K0; type V = V0; type C = CC0[K, V] }"),
      "scala/collection/generic/IsIterableLowPriority.tasty" ->
        ("implicit def isSeqLikeIsIterable[Repr](implicit isSeqLike: IsSeq[Repr]): " +
          "IsIterable[Repr] { type A = isSeqLike.A; type C = isSeqLike.C }")
    )
    for
      library <- testPath("KOMETA_SCALA_LIBRARY_JAR")
      printed <- Kyo.foreach(expected)((entry, _) => Tasty.read(library, entry).map(decode(_)).map(printedMembers))
    yield
      val missing = expected.zip(printed).collect {
        case ((entry, line), members) if !members.contains(line) => s"$entry: $line"
      }
      assert(missing.isEmpty, missing.mkString("\n"))

  "every definition in scala-library and kyo-data decodes" in:
    for
      library <- testPath("KOMETA_SCALA_LIBRARY_JAR")
      kyoData <- testPath("KOMETA_KYO_DATA_JAR")
      problems <- Sync.defer(Chunk(library, kyoData).flatMap(undecoded))
    yield assert(problems.isEmpty, s"${problems.size} undecoded:\n${problems.take(40).mkString("\n")}")

  "a recursive refinement's `this` reads" in:
    // The refined type starts at byte 7.
    val typeMember = node(Tag.REFINEDtype, Seq(nat(Names.T)), int, node(Tag.TYPEBOUNDS, int))
    val method = Seq(Tag.BYNAMEtype, Tag.TYPEREF, nat(Names.T), Tag.RECthis, nat(7))
    val recursive = Tag.RECtype +: node(Tag.REFINEDtype, Seq(nat(Names.f)), typeMember, method)
    val read = members(inPackage(node(Tag.VALDEF, Seq(nat(Names.a)), recursive)))
    val methodResult = read.map(_.collect { case Member.ValDef(_, _, Type.Refined(_, refinements), _) =>
      refinements.last
    })
    val expected = Member.DefDef(
      Name.Simple("f"),
      Set.empty,
      Chunk.empty,
      Type.TypeRef(Type.RecThis, Name.Simple("T")),
      line = Absent
    )
    assert(read.map(_.map(Printer.member)) == Right(Chunk("val a: Int { type T = Int; def f: T }")), read.toString)
    assert(methodResult == Right(Chunk(expected)), methodResult.toString)

  "a match type's case reads its type variables from its type lambda" in:
    // The case's type lambda starts at byte 17.
    val variable = node(Tag.PARAMtype, Seq(nat(17), nat(0)))
    val matchCase = node(Tag.MATCHCASEtype, node(Tag.APPLIEDtype, int, variable), variable)
    val lambda = node(Tag.TYPELAMBDAtype, matchCase, node(Tag.TYPEBOUNDS, int, int), Seq(nat(Names.t)))
    val read = members(inPackage(node(Tag.VALDEF, Seq(nat(Names.a)), node(Tag.MATCHtype, int, int, lambda))))
    assert(read.map(_.map(Printer.member)) == Right(Chunk("val a: Int match { case Int[t] => t }")), read.toString)

  "a method refinement reads its clauses, their modifiers, and a result that depends on a parameter" in:
    // The POLYtype starts at byte 14, its METHODtype at byte 16.
    val method = node(
      Tag.METHODtype,
      node(Tag.PARAMtype, Seq(nat(16), nat(0))),
      node(Tag.PARAMtype, Seq(nat(14), nat(0))),
      Seq(nat(Names.x), Tag.GIVEN)
    )
    val poly = node(Tag.POLYtype, method, node(Tag.TYPEBOUNDS, int, int), Seq(nat(Names.A)))
    val refined = node(Tag.REFINEDtype, Seq(nat(Names.f)), int, poly)
    val read = members(inPackage(node(Tag.VALDEF, Seq(nat(Names.a)), refined)))
    assert(
      read.map(_.map(Printer.member)) == Right(Chunk("val a: Int { def f[A >: Int <: Int](using x: A): x.type }")),
      read.toString
    )

  private def allMembers(packages: Chunk[Package]): Chunk[Member] =
    def withNested(member: Member): Chunk[Member] = member match
      case cls: Member.Class => cls +: cls.members.flatMap(withNested)
      case other             => Chunk(other)
    packages.flatMap(_.members).flatMap(withNested)

  private def printedMembers(packages: Chunk[Package]): Chunk[String] = allMembers(packages).map(Printer.member)

  /** Each definition in `jar` with an unknown type or name, and each file that fails to read. */
  private def undecoded(jar: Path): Chunk[String] =
    Using.resource(ZipFile(jar.toString)): zip =>
      Chunk
        .from(zip.entries.asScala.filter(_.getName.endsWith(".tasty")).toSeq)
        .flatMap: entry =>
          val bytes = Using.resource(zip.getInputStream(entry))(_.readAllBytes())
          Tasty.read(Span.fromUnsafe(bytes)).flatMap(Definitions.read) match
            case Left(error)     => Chunk(s"${entry.getName}: ${error.message}")
            case Right(packages) =>
              allMembers(packages).flatMap: member =>
                val own = member match
                  case cls: Member.Class => unknownTags(cls.copy(members = Chunk.empty))
                  case other             => unknownTags(other)
                if own.isEmpty then Chunk.empty
                else Chunk(s"${entry.getName}: ${Printer.member(member)} (tags ${own.mkString(", ")})")

  private def unknownTags(value: Any): Chunk[Int] = value match
    case Type.Unknown(tag)   => Chunk(tag)
    case Name.Unknown(tag)   => Chunk(tag)
    case values: Iterable[?] => Chunk.from(values).flatMap(unknownTags)
    case product: Product    => Chunk.from(product.productIterator.toSeq).flatMap(unknownTags)
    case _                   => Chunk.empty

  private def testPath(variable: String)(using Frame, AssertScope): Path < Sync =
    System.env[String](variable).map(_.fold(fail(s"$variable isn't set"))(Path(_)))

  private def decode(file: Maybe[TastyFile])(using AssertScope): Chunk[Package] =
    val read = file.getOrElse(fail("the file is missing"))
    Definitions.read(read).fold(error => fail(error.message), identity)

  private def classIn(packages: Chunk[Package], packageName: String, name: Name)(using AssertScope): Member.Class =
    val found = packages
      .filter(_.name == packageName)
      .flatMap(_.members)
      .collectFirst { case found: Member.Class if found.name == name => found }
    found.getOrElse(fail(s"$packageName has no class ${name.show}"))

  private object Tag:
    val UNITconst = 2
    val FINAL = 10
    val LAZY = 14
    val GIVEN = 37
    val EMPTYCLAUSE = 45
    val SPLITCLAUSE = 46
    val SHAREDtype = 61
    val TYPEREFdirect = 63
    val TERMREFpkg = 64
    val RECthis = 66
    val LONGconst = 71
    val BYNAMEtype = 93
    val PRIVATEqualified = 98
    val RECtype = 100
    val TYPEREF = 117
    val PACKAGE = 128
    val VALDEF = 129
    val DEFDEF = 130
    val TYPEPARAM = 133
    val PARAM = 134
    val REFINEDtype = 159
    val APPLIEDtype = 161
    val TYPEBOUNDS = 163
    val TYPEBOUNDStpt = 164
    val POLYtype = 169
    val TYPELAMBDAtype = 170
    val PARAMtype = 172
    val ANNOTATION = 173
    val METHODtype = 180
    val MATCHtype = 190
    val MATCHCASEtype = 192
  end Tag

  private object Names:
    val kometa = 0
    val f = 1
    val A = 2
    val x = 3
    val y = 4
    val Int = 5
    val a = 6
    val b = 7
    val c = 8
    val d = 9
    val e = 10
    val T = 11
    val t = 12

  private val names = Chunk("kometa", "f", "A", "x", "y", "Int", "a", "b", "c", "d", "e", "T", "t").map(Name.Simple(_))

  /** `kometa.Int` */
  private val int = Seq(Tag.TYPEREF, nat(Names.Int), Tag.TERMREFpkg, nat(Names.kometa))

  /** The members of a hand-built ASTs section, each value below 128 so that a number is one byte. */
  private def members(ast: Seq[Int]): Either[ParseError, Chunk[Member]] =
    val section = Section("ASTs", Span.fromUnsafe(ast.map(_.toByte).toArray))
    Definitions.read(TastyFile(TastyHeader(28, 9, 0, "Test"), names, Chunk(section))).map(_.flatMap(_.members))

  /** Package `kometa`, its statements starting at byte 4. */
  private def inPackage(statements: Seq[Int]*): Seq[Int] =
    node(Tag.PACKAGE, Seq(Tag.TERMREFpkg, nat(Names.kometa)), statements.flatten)

  private def node(tag: Int, payload: Seq[Int]*): Seq[Int] =
    val bytes = payload.flatten
    Seq(tag, nat(bytes.size)) ++ bytes

  private def nat(value: Int): Int = value | 0x80
end DefinitionsTest
