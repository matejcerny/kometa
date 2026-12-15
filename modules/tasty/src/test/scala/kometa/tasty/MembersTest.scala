package kometa.tasty

import kometa.domain.{ Module, ModuleClasspath, ModuleId, ModuleName, ParseError, Platform }
import kometa.tasty.domain.*
import kyo.*
import kyo.test.*

/** Own and inherited members of fixture classes and of kyo-data's and scala-library's. */
class MembersTest extends Test[Any]:
  private val fixtures = "KOMETA_TASTY_TEST_CLASSES"

  "a class comes with its companion, without synthetic, private, constructor and `$default$` members" in:
    own(fixtures, "kometa/tasty/fixture/Located.tasty", "kometa.tasty.fixture.Located").map: located =>
      val Chunk(cls, companion) = located.owners: @unchecked
      assert(
        located.owners.map(owner => Printer.member(owner.definition)) == Chunk(
          "final case class Located extends Object, Product, Serializable",
          "object Located extends Object, Product"
        )
      )
      assert(
        shown(cls) == Chunk(
          "val name: String",
          "def plain: Int",
          "def old: Int",
          "val older: Int",
          "protected def guarded: Int",
          "def withDefault(x: Int = ...): Int"
        ),
        shown(cls).toString
      )
      assert(shown(companion) == Chunk("def make(name: String): Located"), shown(companion).toString)

  "primary and secondary constructors, without private ones; none for objects and traits without parameters" in:
    for
      owned <- own(fixtures, "kometa/tasty/fixture/Owned.tasty", "kometa.tasty.fixture.Owned")
      plain <- own(fixtures, "kometa/tasty/fixture/Plain.tasty", "kometa.tasty.fixture.Plain")
      withParams <- own(fixtures, "kometa/tasty/fixture/WithParams.tasty", "kometa.tasty.fixture.WithParams")
      builder <- own(
        "KOMETA_SCALA_LIBRARY_JAR",
        "scala/collection/mutable/StringBuilder.tasty",
        "scala.collection.mutable.StringBuilder"
      )
    yield
      assert(constructors(owned) == Chunk(Chunk("def this(size: Int)", "def this(text: String)"), Chunk.empty))
      assert(constructors(plain) == Chunk(Chunk.empty), constructors(plain).toString)
      assert(constructors(withParams) == Chunk(Chunk("def this(name: String)")), constructors(withParams).toString)
      assert(
        constructors(builder).head == Chunk(
          "def this(underlying: StringBuilder)",
          "def this()",
          "def this(capacity: Int)",
          "def this(str: String)",
          "def this(initCapacity: Int, initValue: String)"
        ),
        constructors(builder).toString
      )

  "every overload is listed" in:
    for
      owned <- own(fixtures, "kometa/tasty/fixture/Owned.tasty", "kometa.tasty.fixture.Owned")
      chunk <- own("KOMETA_KYO_DATA_JAR", "kyo/Chunk.tasty", "kyo.Chunk")
    yield
      val adds = shown(owned.owners.head).filter(_.startsWith("def add"))
      val froms = shown(chunk.owners.last).filter(_.startsWith("def from["))
      assert(adds == Chunk("def add(value: Int): Int", "def add(value: String): Int"), adds.toString)
      assert(
        froms == Chunk(
          "def from[A](values: Array[A]): Indexed[A]",
          "def from[A](source: IterableOnce[A]): Chunk[A]",
          "def from[A](source: Maybe[A]): Chunk[A]",
          "def from[A](source: Option[A]): Chunk[A]"
        ),
        froms.toString
      )

  "nested classes and objects list once each, and read by their full name" in:
    for
      owned <- own(fixtures, "kometa/tasty/fixture/Owned.tasty", "kometa.tasty.fixture.Owned")
      inner <- own(fixtures, "kometa/tasty/fixture/Owned.tasty", "kometa.tasty.fixture.Owned.Inner")
      missing <- own(fixtures, "kometa/tasty/fixture/Owned.tasty", "kometa.tasty.fixture.Owned.Missing")
      unpackaged <- own(fixtures, "Unpackaged.tasty", "Unpackaged")
    yield
      assert(unpackaged.owners.map(shown) == Chunk(Chunk("def value: Int")), unpackaged.owners.toString)
      val nested = shown(owned.owners.head).filter(_.contains("Nested"))
      assert(nested == Chunk("object Nested extends Object"), nested.toString)
      assert(inner.owners.map(shown) == Chunk(Chunk("val label: String")), inner.owners.toString)
      assert(constructors(inner) == Chunk(Chunk("def this(label: String)")), constructors(inner).toString)
      assert(missing.owners.isEmpty, missing.owners.toString)

  "a package object reads by its package's name, and what it holds by theirs" in:
    val entry = "kometa/tasty/fixture/packaged/package.tasty"
    for
      packaged <- own(fixtures, entry, "kometa.tasty.fixture.packaged")
      held <- own(fixtures, entry, "kometa.tasty.fixture.packaged.Held")
      scala <- own("KOMETA_SCALA_LIBRARY_JAR", "scala/package.tasty", "scala")
    yield
      assert(
        packaged.owners.map(owner => Printer.member(owner.definition)) == Chunk("object package extends Object"),
        packaged.owners.toString
      )
      assert(packaged.owners.map(shown) == Chunk(Chunk("def greeting: String", "class Held extends Object")))
      assert(held.owners.map(owner => Printer.member(owner.definition)) == Chunk("class Held extends Object"))
      assert(scala.owners.headOption.exists(shown(_).contains("type Throwable = Throwable")), scala.owners.toString)

  "deprecated members keep their tag" in:
    own(fixtures, "kometa/tasty/fixture/Located.tasty", "kometa.tasty.fixture.Located").map: located =>
      val deprecated = located.owners.head.members.filter(_.modifiers.contains(Modifier.Deprecated)).map(_.name.show)
      assert(deprecated == Chunk("old", "older"), deprecated.toString)

  "members keep their lines, and the file its source path" in:
    own(fixtures, "kometa/tasty/fixture/Located.tasty", "kometa.tasty.fixture.Located").map: located =>
      val Chunk(cls, companion) = located.owners: @unchecked
      val lines = (cls.constructors ++ cls.members ++ companion.members).map(member => (member.name.show, line(member)))
      assert(located.sourcePath == Present("modules/tasty/src/test/scala/kometa/tasty/fixture/Located.scala"))
      assert(Chunk(cls, companion).map(owner => line(owner.definition)) == Chunk(4, 22))
      assert(
        lines == Chunk(
          "<init>" -> 4,
          "name" -> 4,
          "plain" -> 5,
          "old" -> 8,
          "older" -> 11,
          "guarded" -> 15,
          "withDefault" -> 19,
          "make" -> 23
        ),
        lines.toString
      )

  "an opaque type lists its companion's extensions on it, and the companion keeps the rest" in:
    for
      meters <- own(fixtures, "kometa/tasty/fixture/Owned$package.tasty", "kometa.tasty.fixture.Meters")
      maybe <- own("KOMETA_KYO_DATA_JAR", "kyo/Maybe$package.tasty", "kyo.Maybe")
      present <- own("KOMETA_KYO_DATA_JAR", "kyo/Maybe$package.tasty", "kyo.Maybe.Present")
    yield
      assert(
        meters.owners.map(owner => Printer.member(owner.definition)) ==
          Chunk("opaque type Meters = Double", "object Meters extends Object")
      )
      assert(
        meters.owners.map(shown) == Chunk(
          Chunk("extension (meters: Meters) def value: Double"),
          Chunk("def apply(value: Double): Meters", "extension (number: Int) def meters: Meters")
        ),
        meters.owners.map(shown).toString
      )
      val Chunk(maybeType, maybeCompanion) = maybe.owners.map(shown): @unchecked
      assert(maybeType.contains("extension [A](self: Maybe[A]) def get: A"), maybeType.toString)
      assert(maybeType.forall(_.startsWith("extension [A](self: Maybe[A]) ")), maybeType.toString)
      assert(maybeCompanion.contains("def apply[A](v: A): Maybe[A]"), maybeCompanion.toString)
      assert(!maybeCompanion.exists(_.startsWith("extension")), maybeCompanion.toString)
      assert(
        present.owners.map(shown) == Chunk(
          Chunk.empty,
          Chunk("def apply[A](v: A): Present[A]", "def unapply[A](opt: Maybe[A]): Ops[A]")
        ),
        present.owners.map(shown).toString
      )

  "inherited members come by ancestor, nearest first, without overridden, private or filtered owners' ones" in:
    for
      module <- classpath
      child <- own(fixtures, "kometa/tasty/fixture/Child.tasty", "kometa.tasty.fixture.Child")
      inherited <- Members.inherited(child.owners.head, module, limit = 30)
    yield
      assert(
        listed(inherited) == Chunk(
          "java.lang.Runnable: not read",
          "kometa.tasty.fixture.Middle: override def shared: Int; def middle: Int",
          "kometa.tasty.fixture.Base: def base: Int; def overloaded(value: String): Int; protected def guarded: Int"
        ),
        listed(inherited).toString
      )
      val places = inherited.collect:
        case Inherited.From(_, root, sourcePath, _, _) => (root, sourcePath)
      val fixture = Present("modules/tasty/src/test/scala/kometa/tasty/fixture/Inheriting.scala")
      assert(places == Chunk.fill(2)((module.classFolder, fixture)), places.toString)

  "overrides match through type arguments and aliases; a same-named class from another package makes an overload" in:
    for
      module <- classpath
      codec <- own(fixtures, "kometa/tasty/fixture/IntCodec.tasty", "kometa.tasty.fixture.IntCodec")
      timer <- own(fixtures, "kometa/tasty/fixture/JavaTimer.tasty", "kometa.tasty.fixture.JavaTimer")
      version <- own(fixtures, "kometa/tasty/fixture/Version.tasty", "kometa.tasty.fixture.Version")
      fromCodec <- Members.inherited(codec.owners.head, module, limit = 30)
      fromTimer <- Members.inherited(timer.owners.head, module, limit = 30)
      fromVersion <- Members.inherited(version.owners.head, module, limit = 30)
    yield
      assert(
        listed(fromCodec) == Chunk("kometa.tasty.fixture.Encoder: def label(value: A): String"),
        listed(fromCodec).toString
      )
      assert(
        listed(fromTimer) == Chunk("kometa.tasty.fixture.Timer: def sleep(duration: Duration): Unit"),
        listed(fromTimer).toString
      )
      // Through `scala.package.Ordered`, an alias.
      assert(owning(fromVersion, "compare").isEmpty, listed(fromVersion).toString)
      assert(owning(fromVersion, "<") == Chunk("scala.math.Ordered"), listed(fromVersion).toString)

  "the cap lists the nearest ancestors' members and counts the ones it cuts" in:
    for
      module <- classpath
      child <- own(fixtures, "kometa/tasty/fixture/Child.tasty", "kometa.tasty.fixture.Child")
      three <- Members.inherited(child.owners.head, module, limit = 3)
      one <- Members.inherited(child.owners.head, module, limit = 1)
    yield
      assert(
        listed(three) == Chunk(
          "java.lang.Runnable: not read",
          "kometa.tasty.fixture.Middle: override def shared: Int; def middle: Int",
          "kometa.tasty.fixture.Base: def base: Int; 2 hidden"
        ),
        listed(three).toString
      )
      assert(
        listed(one) == Chunk(
          "java.lang.Runnable: not read",
          "kometa.tasty.fixture.Middle: override def shared: Int; 1 hidden",
          "kometa.tasty.fixture.Base: 3 hidden"
        ),
        listed(one).toString
      )

  "kyo's Chunk inherits Scala's collections through aliases, overrides deduped and 30 listed" in:
    for
      module <- classpath
      library <- testPath("KOMETA_SCALA_LIBRARY_JAR")
      chunk <- own("KOMETA_KYO_DATA_JAR", "kyo/Chunk.tasty", "kyo.Chunk")
      capped <- Members.inherited(chunk.owners.head, module, limit = 30)
      all <- Members.inherited(chunk.owners.head, module, limit = Int.MaxValue)
    yield
      val parents = capped.map(parentName)
      assert(
        parents.take(3) == Chunk(
          "scala.collection.immutable.StrictOptimizedSeqOps",
          "scala.collection.StrictOptimizedSeqOps",
          "scala.collection.StrictOptimizedIterableOps"
        ),
        parents.toString
      )
      // Chunk extends `scala.package.Seq`, an alias.
      assert(parents.contains("scala.collection.immutable.Seq"), parents.toString)
      assert(parents == all.map(parentName), all.map(parentName).toString)
      assert(capped.map(listedCount).sum == 30, capped.map(listedCount).toString)
      assert(capped.map(totalCount) == all.map(totalCount), (capped.map(totalCount), all.map(totalCount)).toString)
      assert(capped.lastOption.exists(from => listedCount(from) == 0 && totalCount(from) > 0), capped.toString)
      assert(all.forall(from => totalCount(from) == listedCount(from)), all.map(listedCount).toString)
      assert(all.forall(isFrom(library)), all.toString)
      // Overrides from the nearest ancestor only, also when they rename type parameters.
      assert(
        owning(all, "sorted") == Chunk("scala.collection.immutable.StrictOptimizedSeqOps"),
        owning(all, "sorted").toString
      )
      assert(owning(all, "andThen") == Chunk.fill(2)("scala.PartialFunction"), owning(all, "andThen").toString)
      assert(!listed(all).exists(_.contains("def super$")), listed(all).toString)

  "Java ancestors are named as not read" in:
    for
      module <- classpath
      builder <- own(
        "KOMETA_SCALA_LIBRARY_JAR",
        "scala/collection/mutable/StringBuilder.tasty",
        "scala.collection.mutable.StringBuilder"
      )
      inherited <- Members.inherited(builder.owners.head, module, limit = 30)
    yield
      val notRead = inherited.collect { case Inherited.NotRead(parent) => parent }
      assert(notRead == Chunk("java.lang.CharSequence", "java.lang.Cloneable"), notRead.toString)

  "case classes, case objects, companions, opaque types and value classes inherit nothing from the filtered owners" in:
    for
      module <- classpath
      located <- own(fixtures, "kometa/tasty/fixture/Located.tasty", "kometa.tasty.fixture.Located")
      single <- own(fixtures, "kometa/tasty/fixture/Single.tasty", "kometa.tasty.fixture.Single")
      meters <- own(fixtures, "kometa/tasty/fixture/Owned$package.tasty", "kometa.tasty.fixture.Meters")
      option <- own("KOMETA_SCALA_LIBRARY_JAR", "scala/Option.tasty", "scala.Option")
      durationInt <- own(
        "KOMETA_SCALA_LIBRARY_JAR",
        "scala/concurrent/duration/package.tasty",
        "scala.concurrent.duration.DurationInt"
      )
      owners = located.owners ++ single.owners ++ meters.owners
      inherited <- Kyo.foreach(owners)(Members.inherited(_, module, limit = 30))
      fromOption <- Members.inherited(option.owners.head, module, limit = 30)
      fromDurationInt <- Members.inherited(durationInt.owners.head, module, limit = 30)
    yield
      assert(owners.size == 5 && inherited.forall(_.isEmpty), inherited.toString)
      assert(fromOption.map(parentName) == Chunk("scala.collection.IterableOnce"), listed(fromOption).toString)
      assert(
        fromDurationInt.map(parentName) == Chunk("scala.concurrent.duration.DurationConversions"),
        fromDurationInt.map(parentName).toString
      )

  private def own(variable: String, entry: String, name: String)(using
      Frame,
      AssertScope
  ): OwnMembers < (Sync & Abort[FileSystemException | ParseError]) =
    for
      root <- testPath(variable)
      file <- Tasty.read(root, entry)
      own <- Abort.get(Members.own(file.getOrElse(fail(s"$entry is missing")), name))
    yield own

  private def shown(owner: Owner): Chunk[String] = owner.members.map(Printer.member)

  private def constructors(own: OwnMembers): Chunk[Chunk[String]] =
    own.owners.map(_.constructors.map(Printer.member))

  private def line(member: Member): Int = member.line.fold(0)(_.value)

  private def testPath(variable: String)(using Frame, AssertScope): Path < Sync =
    System.env[String](variable).map(_.fold(fail(s"$variable isn't set"))(Path(_)))

  /** The fixtures' module, compiled against scala-library and kyo-data. */
  private def classpath(using Frame, AssertScope): ModuleClasspath < Sync =
    for
      classes <- testPath(fixtures)
      library <- testPath("KOMETA_SCALA_LIBRARY_JAR")
      kyoData <- testPath("KOMETA_KYO_DATA_JAR")
    yield
      val module =
        Module(ModuleId("tasty"), ModuleName("tasty"), "tasty", Platform.Jvm, isSbtBuild = false, isTest = true)
      ModuleClasspath(module, classes, Chunk(classes, library, kyoData))

  /** Each ancestor as `name: member; member; n hidden`. */
  private def listed(inherited: Chunk[Inherited]): Chunk[String] = inherited.map:
    case Inherited.From(parent, _, _, members, hidden) =>
      val cut = if hidden > 0 then Chunk(s"$hidden hidden") else Chunk.empty
      s"$parent: ${(members.map(Printer.member) ++ cut).mkString("; ")}"
    case Inherited.NotRead(parent) => s"$parent: not read"

  private def parentName(inherited: Inherited): String = inherited match
    case Inherited.From(parent, _, _, _, _) => parent
    case Inherited.NotRead(parent)          => parent

  private def listedCount(inherited: Inherited): Int = inherited match
    case Inherited.From(_, _, _, members, _) => members.size
    case Inherited.NotRead(_)                => 0

  private def totalCount(inherited: Inherited): Int = inherited match
    case Inherited.From(_, _, _, members, hidden) => members.size + hidden
    case Inherited.NotRead(_)                     => 0

  private def isFrom(root: Path)(inherited: Inherited): Boolean = inherited match
    case Inherited.From(_, from, sourcePath, _, _) => from == root && sourcePath.exists(_.startsWith("library/src/"))
    case Inherited.NotRead(_)                      => false

  /** The ancestors listing a member named `name`, once per member. */
  private def owning(inherited: Chunk[Inherited], name: String): Chunk[String] =
    inherited.flatMap:
      case Inherited.From(parent, _, _, members, _) => members.filter(_.name.show == name).map(_ => parent)
      case Inherited.NotRead(_)                     => Chunk.empty
end MembersTest
