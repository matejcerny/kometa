package kometa.tasty

import kometa.domain.ParseError
import kometa.tasty.domain.*
import kyo.*
import kyo.test.*

class PickleDefinitionsTest extends Test[Any]:
  private val scala213 = Type.PackageRef(Name.Qualified(Name.Simple("kometa"), Name.Simple("scala213")))
  private val shapesThis = Type.This(Type.TypeRef(scala213, Name.Simple("Shapes")))

  private def scalaType(name: String): Type = Type.TypeRef(Type.PackageRef(Name.Simple("scala")), Name.Simple(name))

  private val anyBounds = Type.Bounds(scalaType("Nothing"), scalaType("Any"))

  "Shapes's members print in Scala 3 style" in:
    packages("Shapes").map: packages =>
      val shapes = classIn(packages, Name.Simple("Shapes"))
      val members = shapes.members.map(Printer.member)
      val expected = Chunk(
        "val size: Int",
        "private val label: String",
        "def this(size: Int, label: String)",
        "val fixed: Int",
        "var counter: Int",
        "lazy val cached: String",
        "private val hidden: Int",
        "private def packagePrivate: Int",
        "protected def packageProtected: Int",
        "protected def plainProtected: Int",
        "def first: A",
        "def consume(value: B): Unit",
        "def wrapped: F[Int]",
        "def nullary: Int",
        "def empty(): Int",
        "def text: String",
        "def sorted(value: Int)(implicit ordering: Ordering[Int]): Int",
        "def defaulted(value: Int = ..., other: String = ...): Int",
        "def defaulted$default$1: Int",
        "def defaulted$default$2: String",
        "def byName(value: => Int): Int",
        "def repeated(values: Int*): Int",
        "def self: Shapes.this.type",
        "def companion: Shapes.type",
        "def bounded[H[X] <: Seq[X]](values: H[Int]): H[Int]",
        "def poly[C](value: C): C",
        "def inner: Inner.type",
        "def structural: AnyRef { def x: Int }",
        "class Nested extends AnyRef"
      )
      assert(Printer.member(shapes) == "abstract class Shapes[+A, -B, F[_]] extends AnyRef", Printer.member(shapes))
      assert(members == expected, members.mkString("\n"))

  "a class's type parameters have its this as prefix, except in its constructor" in:
    packages("Shapes").map: packages =>
      val shapes = classIn(packages, Name.Simple("Shapes"))
      val first = memberIn(shapes, "first")
      val constructor = memberIn(shapes, "<init>")
      val nested = shapes.members.collectFirst { case nested: Member.Class => nested }.getOrElse(fail("no Nested"))
      val nestedConstructor = memberIn(nested, "<init>")
      val higherKinded = Type.Lambda(Chunk(TypeParam(Name.Unique(Absent, "_$", 1), Set.empty, anyBounds)), anyBounds)
      val typeParams = Chunk(
        TypeParam(Name.Simple("A"), Set.empty, anyBounds),
        TypeParam(Name.Simple("B"), Set.empty, anyBounds),
        TypeParam(Name.Simple("F"), Set.empty, higherKinded)
      )
      val string =
        Type.TypeRef(Type.TermRef(Type.PackageRef(Name.Simple("scala")), Name.Simple("Predef")), Name.Simple("String"))
      val termParams = Chunk(
        TermParam(Name.Simple("size"), Set.empty, scalaType("Int")),
        TermParam(Name.Simple("label"), Set.empty, string)
      )
      assert(
        first == Member
          .DefDef(Name.Simple("first"), Set.empty, Chunk.empty, Type.TypeRef(shapesThis, Name.Simple("A")), Absent),
        first.toString
      )
      assert(
        constructor == Member.DefDef(
          Name.Simple("<init>"),
          Set.empty,
          Chunk(ParamClause.Types(typeParams), ParamClause.Terms(termParams)),
          scalaType("Unit"),
          Absent
        ),
        constructor.toString
      )
      assert(shapes.typeParams.map(_.bounds) == typeParams.map(_.bounds), shapes.typeParams.toString)
      assert(
        nestedConstructor == Member.DefDef(
          Name.Simple("<init>"),
          Set.empty,
          Chunk(
            ParamClause.Terms(
              Chunk(TermParam(Name.Simple("value"), Set.empty, Type.TypeRef(shapesThis, Name.Simple("A"))))
            )
          ),
          scalaType("Unit"),
          Absent
        ),
        nestedConstructor.toString
      )

  "setters, fields and extension methods are left out, and a trait's initializer is its constructor" in:
    Kyo
      .foreach(fixtures)(packages)
      .map: read =>
        val names = read.flatten.flatMap(_.members).flatMap(withNested).map(_.name.show)
        val hidden = names.filter: name =>
          name.endsWith("_=") || name.endsWith(" ") || Chunk("$extension", "$init$").exists(name.contains)
        assert(names.contains("plus") && names.contains("counter"), names.toString)
        assert(hidden.isEmpty, hidden.toString)
        val codecMembers = classIn(read.flatten, Name.Simple("Codec")).members.map(Printer.member)
        assert(codecMembers.contains("def this()"), codecMembers.toString)

  "flags, privateWithin, implicit and default parameters, and macros decode as modifiers" in:
    Kyo
      .foreach(Chunk("Shapes", "Codec", "Color", "Rgb"))(packages)
      .map: read =>
        val Chunk(shapesFile, codecFile, colorFile, rgbFile) = read: @unchecked
        val shapes = classIn(shapesFile, Name.Simple("Shapes"))
        val companion = classIn(shapesFile, Name.ObjectClass(Name.Simple("Shapes")))
        val rgbCompanion = classIn(rgbFile, Name.ObjectClass(Name.Simple("Rgb")))
        def modifiers(cls: Member.Class, name: String): Set[Modifier] = memberIn(cls, name).modifiers
        def params(name: String): Chunk[TermParam] = memberIn(shapes, name) match
          case method: Member.DefDef => method.paramClauses.collect { case ParamClause.Terms(params) => params }.flatten
          case other                 => fail(s"$name isn't a method: $other")
        val expected = Chunk(
          "label" -> Set(Modifier.Private, Modifier.Local),
          "packagePrivate" -> Set(Modifier.Private, Modifier.Qualified),
          "packageProtected" -> Set(Modifier.Protected),
          "counter" -> Set(Modifier.Mutable),
          "cached" -> Set(Modifier.Lazy)
        )
        expected.foreach((name, set) => assert(modifiers(shapes, name) == set, s"$name: ${modifiers(shapes, name)}"))
        assert(modifiers(companion, "constant") == Set(Modifier.Macro), modifiers(companion, "constant").toString)
        assert(classIn(codecFile, Name.Simple("Codec")).modifiers == Set(Modifier.Trait))
        assert(classIn(colorFile, Name.Simple("Color")).modifiers == Set(Modifier.Sealed, Modifier.Trait))
        assert(classIn(rgbFile, Name.Simple("Rgb")).modifiers == Set(Modifier.Case))
        assert(!modifiers(rgbCompanion, "apply").contains(Modifier.Case), modifiers(rgbCompanion, "apply").toString)
        assert(params("sorted").map(_.modifiers) == Chunk(Set.empty, Set(Modifier.Implicit)), params("sorted").toString)
        assert(
          params("defaulted").map(_.modifiers) == Chunk.fill(2)(Set(Modifier.HasDefault)),
          params("defaulted").toString
        )
        assert(
          shapes.typeParams.map(_.modifiers) == Chunk(Set(Modifier.Covariant), Set(Modifier.Contravariant), Set.empty),
          shapes.typeParams.toString
        )

  "an object is a value of its class's type, whose self type is the object" in:
    packages("Shapes").map: packages =>
      val members = packages.filter(_.name == "kometa.scala213").flatMap(_.members)
      val shapesClass = Type.TypeRef(scala213, Name.ObjectClass(Name.Simple("Shapes")))
      val companion = classIn(packages, Name.ObjectClass(Name.Simple("Shapes")))
      val inner = companion.members
        .collectFirst { case inner: Member.Class if inner.name == Name.ObjectClass(Name.Simple("Inner")) => inner }
        .getOrElse(fail("no Inner"))
      assert(
        members.contains(Member.ValDef(Name.Simple("Shapes"), Set(Modifier.Object), shapesClass, Absent)),
        members.toString
      )
      assert(companion.selfType == Present(Type.TermRef(scala213, Name.Simple("Shapes"))), companion.selfType.toString)
      assert(
        inner.selfType == Present(Type.TermRef(Type.This(shapesClass), Name.Simple("Inner"))),
        inner.selfType.toString
      )

  "type members, literal, refined, existential and annotated types print in Scala 3 style" in:
    packages("TypeMembers").map: packages =>
      val members = classIn(packages, Name.Simple("TypeMembers")).members.map(Printer.member)
      val expected = Chunk(
        "def this()",
        "type Alias = List[Int]",
        "type Abstract",
        "type Bounded >: Null <: AnyRef",
        "type Constructor[X] = Map[X, Int]",
        "type HigherKinded[+X] <: Seq[X]",
        "final val int: -3",
        "final val long: 4L",
        "final val float: 1.5f",
        "final val double: 2.5",
        "final val char: 'c'",
        "final val boolean: true",
        "final val text: \"$colon\"",
        "final val cls: classOf[String]",
        "val literal: 42",
        "def structural: AnyRef { type T <: AnyRef; def get: T; val size: Int }",
        "def compound: Serializable & Cloneable",
        "def wildcard: Class[?]",
        "def boundedWildcard: Map[? <: Number, ? >: Null]",
        "def existential: Map[?, ?]",
        "def annotated: List[A]",
        "def oldMethod: Int",
        "val oldValue: Int",
        "type OldType = Int"
      )
      assert(members == expected, members.mkString("\n"))

  "type members, literal types, refinements and existentials decode to the shapes .tasty files have" in:
    packages("TypeMembers").map: packages =>
      val cls = classIn(packages, Name.Simple("TypeMembers"))
      val typeMembersThis = Type.This(Type.TypeRef(scala213, Name.Simple("TypeMembers")))
      val higherKinded = memberIn(cls, "HigherKinded")
      val param = Type.TypeRef(Type.NoPrefix, Name.Simple("X"))
      val seq = Type.TypeRef(
        Type.TermRef(Type.PackageRef(Name.Simple("scala")), Name.Simple("package")),
        Name.Simple("Seq")
      )
      def result(name: String): Type = memberIn(cls, name) match
        case method: Member.DefDef => method.result
        case value: Member.ValDef  => value.tpe
        case other                 => fail(s"$name has no type: $other")
      assert(
        higherKinded == Member.TypeDef(
          Name.Simple("HigherKinded"),
          Set.empty,
          Type.Lambda(
            Chunk(TypeParam(Name.Simple("X"), Set(Modifier.Covariant), anyBounds)),
            Type.Bounds(scalaType("Nothing"), Type.Applied(seq, Chunk(param)))
          ),
          Absent
        ),
        higherKinded.toString
      )
      assert(result("int") == Type.Literal(Constant.IntValue(-3)), result("int").toString)
      assert(result("text") == Type.Literal(Constant.StringValue("$colon")), result("text").toString)
      result("structural") match
        case Type.Refined(_, Chunk(typeMember, get, size)) =>
          assert(typeMember.modifiers.isEmpty && get.modifiers.isEmpty && size.modifiers.isEmpty)
          assert(
            get == Member.DefDef(
              Name.Simple("get"),
              Set.empty,
              Chunk.empty,
              Type.TypeRef(Type.RecThis, Name.Simple("T")),
              Absent
            ),
            get.toString
          )
        case other => fail(s"structural isn't a refinement of three: $other")
      result("compound") match
        case Type.And(Type.TypeRef(_, Name.Simple("Serializable")), Type.TypeRef(_, Name.Simple("Cloneable"))) => ()
        case other => fail(s"compound isn't an intersection: $other")
      result("wildcard") match
        case Type.Applied(Type.TypeRef(_, Name.Simple("Class")), Chunk(bounds)) =>
          assert(bounds == anyBounds, bounds.toString)
        case other => fail(s"wildcard isn't Class[?]: $other")
      val map =
        Type.TypeRef(Type.TermRef(Type.PackageRef(Name.Simple("scala")), Name.Simple("Predef")), Name.Simple("Map"))
      assert(
        result("existential") == Type.Applied(map, Chunk(anyBounds, anyBounds)),
        result("existential").toString
      )
      assert(
        result("annotated") == Type.Applied(
          Type.TypeRef(
            Type.TermRef(Type.PackageRef(Name.Simple("scala")), Name.Simple("package")),
            Name.Simple("List")
          ),
          Chunk(Type.TypeRef(typeMembersThis, Name.Simple("A")))
        ),
        result("annotated").toString
      )

  "@deprecated decodes as a modifier" in:
    for
      typeMembers <- packages("TypeMembers")
      old <- packages("Old")
    yield
      val cls = classIn(typeMembers, Name.Simple("TypeMembers"))
      val deprecated = Chunk("oldMethod", "oldValue", "OldType").map(memberIn(cls, _).modifiers)
      assert(deprecated.forall(_ == Set(Modifier.Deprecated)), deprecated.toString)
      assert(classIn(old, Name.Simple("Old")).modifiers == Set(Modifier.Deprecated))
      assert(!memberIn(cls, "int").modifiers.contains(Modifier.Deprecated))

  "no type is undecoded" in:
    Kyo
      .foreach(fixtures)(packages)
      .map: read =>
        val undecoded = read.flatten
          .flatMap(_.members)
          .flatMap(withNested)
          .filter:
            case cls: Member.Class => cls.copy(members = Chunk.empty).toString.contains("Unknown(")
            case other             => other.toString.contains("Unknown(")
          .map(_.name.show)
        assert(undecoded.isEmpty, undecoded.toString)

  "a package object, symbolic names, a source file and a self type" in:
    for
      packageObject <- packages("package")
      plain <- packages("Plain")
      codec <- packages("Codec")
      file <- classFile("Shapes")
    yield
      val topLevel = classIn(packageObject, Name.ObjectClass(Name.Simple("package")))
      val plainNames = classIn(plain, Name.Simple("Plain")).members.map(_.name)
      val selfType = classIn(codec, Name.Simple("Codec")).selfType.map(Printer.tpe)
      assert(Printer.member(topLevel) == "object package extends AnyRef", Printer.member(topLevel))
      assert(topLevel.members.map(Printer.member).contains("def topLevel: Int"), topLevel.members.toString)
      assert(Chunk("::", "→").map(Name.Simple(_)).forall(plainNames.contains), plainNames.toString)
      assert(PickleDefinitions.sourcePath(file) == Present("Shapes.scala"))
      assert(selfType == Present("Shapes[A, A, List]"), selfType.toString)

  "a cyclic signature fails" in:
    // Package `p`'s value `x`, whose type applies `p$` to itself.
    val pickle = Pickle(
      5,
      2,
      Chunk(
        PickleEntry.TermName("x"),
        other(10, 2),
        PickleEntry.TermName("p"),
        other(8, 0, 1, 0, 4),
        other(16, 5, 1, 4),
        other(12)
      )
    )
    val read = PickleDefinitions.read(pickle)
    assert(read == Left(ParseError("types or owners nest deeper than 500")), read.toString)

  private val fixtures =
    Chunk(
      "Shapes",
      "Codec",
      "Color",
      "Rgb",
      "Black",
      "Meters",
      "package",
      "Plain",
      "Macros",
      "LongSignature",
      "TypeMembers",
      "Old"
    )

  private def classFile(name: String)(using Frame, AssertScope): ClassFile < (Sync & Abort[FileSystemException]) =
    val variable = "KOMETA_SCALA213_CLASSES"
    for
      folder <- System.env[String](variable).map(_.fold(fail(s"$variable isn't set"))(Path(_)))
      bytes <- Path.runReadOnly((folder / s"kometa/scala213/$name.class").readBytes)
    yield ClassFiles.read(bytes).fold(error => fail(s"$name: ${error.message}"), identity)

  private def packages(name: String)(using Frame, AssertScope): Chunk[Package] < (Sync & Abort[FileSystemException]) =
    classFile(name).map(PickleDefinitions.read(_).fold(error => fail(s"$name: ${error.message}"), identity))

  private def classIn(packages: Chunk[Package], name: Name)(using AssertScope): Member.Class =
    val found = packages
      .filter(_.name == "kometa.scala213")
      .flatMap(_.members)
      .collectFirst { case found: Member.Class if found.name == name => found }
    found.getOrElse(fail(s"kometa.scala213 has no class ${name.show}"))

  private def memberIn(cls: Member.Class, name: String)(using AssertScope): Member =
    cls.members.find(_.name == Name.Simple(name)).getOrElse(fail(s"${cls.name.show} has no $name"))

  private def withNested(member: Member): Chunk[Member] = member match
    case cls: Member.Class => cls +: cls.members.flatMap(withNested)
    case other             => Chunk(other)

  /** An entry with `tag` and `references`, each below 128 so that a number is one byte. */
  private def other(tag: Int, references: Int*): PickleEntry =
    PickleEntry.Other(tag, Span.fromUnsafe(references.map(_.toByte).toArray))
end PickleDefinitionsTest
