package kometa.tasty

import kometa.domain.{ Module, ModuleClasspath, ModuleId, ModuleName, ParseError, Platform }
import kometa.tasty.domain.*
import kyo.*
import kyo.test.*

/** Own and inherited members of fixture classes and of kyo-data's and scala-library's. */
class MembersTest extends Test[Any]:
  private val fixtures = "KOMETA_TASTY_TEST_CLASSES"
  private val scala213 = "KOMETA_SCALA213_CLASSES"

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
      inherited <- Members.inherited(
        child.owners.head,
        "kometa.tasty.fixture.Child",
        module,
        limit = 30,
        includeHidden = false
      )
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
      fromCodec <- Members.inherited(
        codec.owners.head,
        "kometa.tasty.fixture.IntCodec",
        module,
        limit = 30,
        includeHidden = false
      )
      fromTimer <- Members.inherited(
        timer.owners.head,
        "kometa.tasty.fixture.JavaTimer",
        module,
        limit = 30,
        includeHidden = false
      )
      fromVersion <- Members.inherited(
        version.owners.head,
        "kometa.tasty.fixture.Version",
        module,
        limit = 30,
        includeHidden = false
      )
    yield
      assert(
        listed(fromCodec) == Chunk(
          "kometa.tasty.fixture.Encoder: def label(value: Int): String; " +
            "def widen[C >: Int](values: List[Int] | Option[Int & C]): IntCodec.this.type; " +
            "def first(pair: Object { def first: Int }): Int match { case Int => Int }; type Pair[X] = (Int, X)"
        ),
        listed(fromCodec).toString
      )
      assert(
        listed(fromTimer) == Chunk("kometa.tasty.fixture.Timer: def sleep(duration: Duration): Unit"),
        listed(fromTimer).toString
      )
      // Through `scala.package.Ordered`, an alias.
      assert(owning(fromVersion, "compare").isEmpty, listed(fromVersion).toString)
      assert(owning(fromVersion, "<") == Chunk("scala.math.Ordered"), listed(fromVersion).toString)

  "an object's `this.type` prints as its singleton type, declared or inherited" in:
    for
      module <- classpath
      item <- own(fixtures, "kometa/tasty/fixture/Item.tasty", "kometa.tasty.fixture.Item")
      inherited <- Members.inherited(
        item.owners.head,
        "kometa.tasty.fixture.Item",
        module,
        limit = 30,
        includeHidden = false
      )
    yield
      assert(item.owners.map(shown) == Chunk(Chunk("def self: Item.type")), item.owners.map(shown).toString)
      assert(listed(inherited) == Chunk("kometa.tasty.fixture.Fluent: def next: Item.type"), listed(inherited).toString)

  "the cap lists the nearest ancestors' members and counts the ones it cuts" in:
    for
      module <- classpath
      child <- own(fixtures, "kometa/tasty/fixture/Child.tasty", "kometa.tasty.fixture.Child")
      three <- Members.inherited(
        child.owners.head,
        "kometa.tasty.fixture.Child",
        module,
        limit = 3,
        includeHidden = false
      )
      one <- Members.inherited(
        child.owners.head,
        "kometa.tasty.fixture.Child",
        module,
        limit = 1,
        includeHidden = false
      )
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
      capped <- Members.inherited(chunk.owners.head, "kyo.Chunk", module, limit = 30, includeHidden = false)
      all <- Members.inherited(chunk.owners.head, "kyo.Chunk", module, limit = Int.MaxValue, includeHidden = false)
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

  "inherited members read as the class sees them: its type arguments, type lambdas applied, and its `this`" in:
    for
      module <- classpath
      chunk <- own("KOMETA_KYO_DATA_JAR", "kyo/Chunk.tasty", "kyo.Chunk")
      fromClass <- Members.inherited(
        chunk.owners.head,
        "kyo.Chunk",
        module,
        limit = Int.MaxValue,
        includeHidden = false
      )
      fromCompanion <- Members.inherited(
        chunk.owners.last,
        "kyo.Chunk",
        module,
        limit = Int.MaxValue,
        includeHidden = false
      )
    yield
      // Chunk declares `map` and `filter`; `flatMap` and `filterNot` are declared returning `CC[B]` and `C`.
      val shown =
        Chunk("flatMap", "filterNot", "sorted", "toSeq", "empty", "zipAll").flatMap(declarations(fromClass, _))
      assert(
        shown == Chunk(
          "override def flatMap[B](f: A => IterableOnce[B]): Chunk[B]",
          "override def filterNot(pred: A => Boolean): Chunk[A]",
          "override def sorted[B >: A](implicit ord: Ordering[B]): Chunk[A]",
          "override final def toSeq: Chunk.this.type",
          // From `IterableFactoryDefaults`, also a parent of `Seq` and `Iterable` with `CC` as themselves.
          "override def empty: Chunk[A]",
          "def zipAll[A1 >: A, B](that: Iterable[B], thisElem: A1, thatElem: B): Chunk[(A1, B)]"
        ),
        shown.toString
      )
      val fills = declarations(fromCompanion, "fill")
      assert(fills.headOption.contains("override def fill[A](n: Int)(elem: => A): Chunk[A]"), fills.toString)
      assert(fills.contains("def fill[A](n1: Int, n2: Int)(elem: => A): Chunk[Chunk[A]]"), fills.toString)

  "a type parameter named like a type substituted into it is renamed; one only shadowing stays" in:
    for
      module <- classpath
      box <- own(fixtures, "kometa/tasty/fixture/Box.tasty", "kometa.tasty.fixture.Box")
      inherited <- Members.inherited(
        box.owners.head,
        "kometa.tasty.fixture.Box",
        module,
        limit = 30,
        includeHidden = false
      )
    yield
      // `B1` is taken by `mapped`'s own parameter.
      assert(
        listed(inherited) == Chunk(
          "kometa.tasty.fixture.Mapper: def mapped[B2, B1](f: Map[A, B] => B2, g: B2 => B1): List[B1]; " +
            "def shadowed[A](value: A): A; type Pair[B1] = (Map[A, B], B1); " +
            "trait Paired[B1] extends Object, Mapper[(Map[A, B], B1)]"
        ),
        listed(inherited).toString
      )

  "covariant type arguments merge across parents: the narrower one, else both" in:
    for
      module <- classpath
      stack <- own(fixtures, "kometa/tasty/fixture/Stack.tasty", "kometa.tasty.fixture.Stack")
      crate <- own(fixtures, "kometa/tasty/fixture/Crate.tasty", "kometa.tasty.fixture.Crate")
      mixed <- own(fixtures, "kometa/tasty/fixture/Mixed.tasty", "kometa.tasty.fixture.Mixed")
      fromStack <- Members.inherited(
        stack.owners.head,
        "kometa.tasty.fixture.Stack",
        module,
        limit = 30,
        includeHidden = false
      )
      fromCrate <- Members.inherited(
        crate.owners.head,
        "kometa.tasty.fixture.Crate",
        module,
        limit = 30,
        includeHidden = false
      )
      fromMixed <- Members.inherited(
        mixed.owners.head,
        "kometa.tasty.fixture.Mixed",
        module,
        limit = 30,
        includeHidden = false
      )
      lists <- own(fixtures, "kometa/tasty/fixture/Lists.tasty", "kometa.tasty.fixture.Lists")
      fromLists <- Members.inherited(
        lists.owners.head,
        "kometa.tasty.fixture.Lists",
        module,
        limit = 30,
        includeHidden = false
      )
    yield
      val items = Chunk(fromStack, fromCrate, fromMixed, fromLists).flatMap(declarations(_, "items"))
      assert(
        items == Chunk(
          "def items: Stack[A]",
          "def items: Stack[Int]",
          "def items: Pile[Int] & Row[Int]",
          "def items: List[String]"
        ),
        items.toString
      )

  "merging tells subtypes by the classes type arguments and bounds name, ancestors or not" in:
    for
      module <- classpath
      bagOps <- own(fixtures, "kometa/tasty/fixture/BagOps.tasty", "kometa.tasty.fixture.BagOps")
      toteOps <- own(fixtures, "kometa/tasty/fixture/ToteOps.tasty", "kometa.tasty.fixture.ToteOps")
      fromBagOps <- Members.inherited(
        bagOps.owners.head,
        "kometa.tasty.fixture.BagOps",
        module,
        limit = 30,
        includeHidden = false
      )
      fromToteOps <- Members.inherited(
        toteOps.owners.head,
        "kometa.tasty.fixture.ToteOps",
        module,
        limit = 30,
        includeHidden = false
      )
    yield
      val rebuilt = Chunk(fromBagOps, fromToteOps).flatMap(declarations(_, "rebuilt"))
      assert(
        rebuilt == Chunk("def rebuilt[B](f: A => B): Bag[B]", "def rebuilt[B](f: A => B): CC[B]"),
        rebuilt.toString
      )

  "the class's self type merges into its ancestors' type arguments, first, without joining the linearization" in:
    for
      module <- classpath
      tidy <- own(fixtures, "kometa/tasty/fixture/Tidy.tasty", "kometa.tasty.fixture.Tidy")
      inherited <- Members.inherited(
        tidy.owners.head,
        "kometa.tasty.fixture.Tidy",
        module,
        limit = 30,
        includeHidden = false
      )
    yield assert(
      listed(inherited) == Chunk("kometa.tasty.fixture.Shelf: def items: Pile[A] & Coll[A]"),
      listed(inherited).toString
    )

  "a type argument naming an alias with its target's full name, like a companion's class, doesn't loop" in:
    for
      module <- classpath
      walker <- own(fixtures, "kometa/tasty/fixture/Tree.tasty", "kometa.tasty.fixture.Tree.Walker")
      inherited <- Members.inherited(
        walker.owners.head,
        "kometa.tasty.fixture.Tree.Walker",
        module,
        limit = 30,
        includeHidden = false
      )
    yield
      val items = declarations(inherited, "items")
      assert(items == Chunk("def items: Node"), items.toString)

  "`toString()` hides `toString`, and a private class parameter hides nothing" in:
    for
      module <- classpath
      sized <- own(fixtures, "kometa/tasty/fixture/Sized.tasty", "kometa.tasty.fixture.Sized")
      inherited <- Members.inherited(
        sized.owners.head,
        "kometa.tasty.fixture.Sized",
        module,
        limit = 30,
        includeHidden = false
      )
    yield assert(listed(inherited) == Chunk("kometa.tasty.fixture.Shown: def size: Int"), listed(inherited).toString)

  "a method hides only one with as many type parameters: `MapOps.map[K2, V2]` keeps `IterableOps.map[B]`" in:
    for
      module <- classpath
      map <- own("KOMETA_SCALA_LIBRARY_JAR", "scala/collection/AbstractMap.tasty", "scala.collection.AbstractMap")
      inherited <- Members.inherited(
        map.owners.head,
        "scala.collection.AbstractMap",
        module,
        limit = Int.MaxValue,
        includeHidden = false
      )
    yield assert(
      owning(inherited, "map") == Chunk("scala.collection.MapOps", "scala.collection.IterableOps"),
      owning(inherited, "map").toString
    )

  "a parameter type in package `scala` may be an alias: `scala.IterableOnce` is `scala.collection.IterableOnce`" in:
    for
      module <- classpath
      bitSet <- own(
        "KOMETA_SCALA_LIBRARY_JAR",
        "scala/collection/immutable/BitSet.tasty",
        "scala.collection.immutable.BitSet"
      )
      inherited <- Members.inherited(
        bitSet.owners.head,
        "scala.collection.immutable.BitSet",
        module,
        limit = Int.MaxValue,
        includeHidden = false
      )
    yield assert(
      owning(inherited, "zip") == Chunk("scala.collection.StrictOptimizedIterableOps"),
      owning(inherited, "zip").toString
    )

  "a package reads the same as a package path or a term path: `ListBuffer.patchInPlace` hides `Buffer`'s" in:
    for
      module <- classpath
      buffer <- own(
        "KOMETA_SCALA_LIBRARY_JAR",
        "scala/collection/mutable/ListBuffer.tasty",
        "scala.collection.mutable.ListBuffer"
      )
      inherited <- Members.inherited(
        buffer.owners.head,
        "scala.collection.mutable.ListBuffer",
        module,
        limit = Int.MaxValue,
        includeHidden = false
      )
    yield assert(owning(inherited, "patchInPlace").isEmpty, owning(inherited, "patchInPlace").toString)

  "a class extending `A => B` under capture checking, `scala.ImpureFunction1`, inherits from `scala.Function1`" in:
    for
      module <- classpath
      impure <- own(fixtures, "kometa/tasty/fixture/Impure.tasty", "kometa.tasty.fixture.Impure")
      inherited <- Members.inherited(
        impure.owners.head,
        "kometa.tasty.fixture.Impure",
        module,
        limit = 30,
        includeHidden = false
      )
    yield
      assert(inherited.map(parentName) == Chunk("scala.Function1"), listed(inherited).toString)
      assert(
        declarations(inherited, "compose") == Chunk("def compose[A](g: A => Int): A => String"),
        listed(inherited).toString
      )

  "a parent nested in an ancestor or in the self type reads under its real name" in:
    for
      module <- classpath
      fromAncestor <- own(fixtures, "kometa/tasty/fixture/Sub.tasty", "kometa.tasty.fixture.Sub.FromAncestor")
      fromSelf <- own(fixtures, "kometa/tasty/fixture/BuilderImpl.tasty", "kometa.tasty.fixture.BuilderImpl.FromSelf")
      keySet <- own(
        "KOMETA_SCALA_LIBRARY_JAR",
        "scala/collection/SortedMapOps.tasty",
        "scala.collection.SortedMapOps.KeySortedSet"
      )
      inheritedFromAncestor <- Members.inherited(
        fromAncestor.owners.head,
        "kometa.tasty.fixture.Sub.FromAncestor",
        module,
        limit = 30,
        includeHidden = false
      )
      inheritedFromSelf <- Members.inherited(
        fromSelf.owners.head,
        "kometa.tasty.fixture.BuilderImpl.FromSelf",
        module,
        limit = 30,
        includeHidden = false
      )
      inheritedKeySet <- Members.inherited(
        keySet.owners.head,
        "scala.collection.SortedMapOps.KeySortedSet",
        module,
        limit = Int.MaxValue,
        includeHidden = false
      )
    yield
      assert(
        listed(inheritedFromAncestor) == Chunk("kometa.tasty.fixture.Outer.Inner: def inner: Int"),
        listed(inheritedFromAncestor).toString
      )
      assert(
        listed(inheritedFromSelf) == Chunk("kometa.tasty.fixture.Builders.Source: def source: Int"),
        listed(inheritedFromSelf).toString
      )
      val parents = inheritedKeySet.map(parentName)
      assert(parents.contains("scala.collection.MapOps.GenKeySet"), listed(inheritedKeySet).toString)
      val notRead = inheritedKeySet.collect { case Inherited.NotRead(parent) => parent }
      assert(notRead.isEmpty, notRead.toString)

  "a parent nested in its companion's ancestor reads from the object: `trait Companion extends Companion.Nested`" in:
    for
      module <- classpath
      companion <- own(fixtures, "kometa/tasty/fixture/Companion.tasty", "kometa.tasty.fixture.Companion")
      inherited <- Members.inherited(
        companion.owners.head,
        "kometa.tasty.fixture.Companion",
        module,
        limit = 30,
        includeHidden = false
      )
    yield assert(
      listed(inherited) == Chunk("kometa.tasty.fixture.Nests.Nested: def nested: Int"),
      listed(inherited).toString
    )

  "a parent written as an applied type lambda, `([T] =>> NumericRange[T])[T]`, reads as the class it applies" in:
    for
      module <- classpath
      exclusive <- own(
        "KOMETA_SCALA_LIBRARY_JAR",
        "scala/collection/immutable/NumericRange.tasty",
        "scala.collection.immutable.NumericRange.Exclusive"
      )
      booleanProp <- own(
        "KOMETA_SCALA_LIBRARY_JAR",
        "scala/sys/BooleanProp.tasty",
        "scala.sys.BooleanProp.BooleanPropImpl"
      )
      fromExclusive <- Members.inherited(
        exclusive.owners.head,
        "scala.collection.immutable.NumericRange.Exclusive",
        module,
        limit = Int.MaxValue,
        includeHidden = false
      )
      fromBooleanProp <- Members.inherited(
        booleanProp.owners.head,
        "scala.sys.BooleanProp.BooleanPropImpl",
        module,
        limit = Int.MaxValue,
        includeHidden = false
      )
    yield
      assert(
        fromExclusive.map(parentName).contains("scala.collection.immutable.NumericRange"),
        listed(fromExclusive).toString
      )
      assert(fromBooleanProp.map(parentName).contains("scala.sys.PropImpl"), listed(fromBooleanProp).toString)

  "a nested parent sees its outer type parameters from its prefix: `SortedMapOps.this.K` for `MapOps.this.K`" in:
    for
      module <- classpath
      lazySet <- own(
        "KOMETA_SCALA_LIBRARY_JAR",
        "scala/collection/immutable/SortedMapOps.tasty",
        "scala.collection.immutable.SortedMapOps.LazyImmutableKeySortedSet"
      )
      keySet <- own(
        "KOMETA_SCALA_LIBRARY_JAR",
        "scala/collection/SortedMapOps.tasty",
        "scala.collection.SortedMapOps.KeySortedSet"
      )
      fromLazySet <- Members.inherited(
        lazySet.owners.head,
        "scala.collection.immutable.SortedMapOps.LazyImmutableKeySortedSet",
        module,
        limit = Int.MaxValue,
        includeHidden = false
      )
      fromKeySet <- Members.inherited(
        keySet.owners.head,
        "scala.collection.SortedMapOps.KeySortedSet",
        module,
        limit = Int.MaxValue,
        includeHidden = false
      )
    yield
      assert(declarations(fromLazySet, "head") == Chunk("def head: K"), declarations(fromLazySet, "head").toString)
      assert(
        owning(fromKeySet, "contains") == Chunk("scala.collection.MapOps.GenKeySet"),
        owning(fromKeySet, "contains").toString
      )

  "Java ancestors are named as not read" in:
    for
      module <- classpath
      builder <- own(
        "KOMETA_SCALA_LIBRARY_JAR",
        "scala/collection/mutable/StringBuilder.tasty",
        "scala.collection.mutable.StringBuilder"
      )
      inherited <- Members.inherited(
        builder.owners.head,
        "scala.collection.mutable.StringBuilder",
        module,
        limit = 30,
        includeHidden = false
      )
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
      owners = located.owners.map(_ -> "kometa.tasty.fixture.Located") ++
        single.owners.map(_ -> "kometa.tasty.fixture.Single") ++
        meters.owners.map(_ -> "kometa.tasty.fixture.Meters")
      inherited <- Kyo.foreach(owners)((owner, name) =>
        Members.inherited(owner, name, module, limit = 30, includeHidden = false)
      )
      fromOption <- Members.inherited(option.owners.head, "scala.Option", module, limit = 30, includeHidden = false)
      fromDurationInt <- Members.inherited(
        durationInt.owners.head,
        "scala.concurrent.duration.DurationInt",
        module,
        limit = 30,
        includeHidden = false
      )
    yield
      assert(owners.size == 5 && inherited.forall(_.isEmpty), inherited.toString)
      assert(fromOption.map(parentName) == Chunk("scala.collection.IterableOnce"), listed(fromOption).toString)
      assert(
        fromDurationInt.map(parentName) == Chunk("scala.concurrent.duration.DurationConversions"),
        fromDurationInt.map(parentName).toString
      )

  "a Scala 2.13 class comes with its companion, from its class file" in:
    for
      classes <- testPath(scala213)
      plain <- looked("kometa.scala213.Plain", classes)
      shapes <- looked("kometa.scala213.Shapes", classes)
    yield
      assert(
        plain.sourcePath == Present("Plain.scala") && plain.owners.map(shown) == Chunk(
          Chunk("def ::(value: Int): Plain", "def →(value: Int): Plain"),
          Chunk("class Nested extends AnyRef")
        ),
        plain.toString
      )
      assert(shapes.owners.flatMap(shown).contains("def first: A"), shapes.owners.map(shown).toString)

  "a Scala 2.13 package object comes with its members, from its class file" in:
    for
      classes <- testPath(scala213)
      packageObject <- looked("kometa.scala213", classes)
    yield assert(packageObject.owners.map(shown) == Chunk(Chunk("def topLevel: Int")), packageObject.toString)

  "scala-library 2.13's List comes with its own members" in:
    for
      library <- testPath("KOMETA_SCALA213_LIBRARY_JAR")
      list <- looked("scala.collection.immutable.List", library)
    yield
      val Chunk(cls, companion) = list.owners.map(shown): @unchecked
      assert(cls.contains("def ::[B >: A](elem: B): List[B]"), cls.toString)
      assert(companion.exists(_.startsWith("def from[B]")), companion.toString)

  "a Scala 3 class inherits from a Scala 2.13 parent with its type arguments, through a Scala 2.13 alias" in:
    for
      classes <- testPath(fixtures)
      library <- testPath("KOMETA_SCALA213_LIBRARY_JAR")
      version <- own(fixtures, "kometa/tasty/fixture/Version.tasty", "kometa.tasty.fixture.Version")
      inherited <- Members.inherited(
        version.owners.head,
        "kometa.tasty.fixture.Version",
        module(classes, library),
        limit = 30,
        includeHidden = false
      )
    yield assert(
      listed(inherited) == Chunk(
        "scala.math.Ordered: def <(that: Version): Boolean; def >(that: Version): Boolean; " +
          "def <=(that: Version): Boolean; def >=(that: Version): Boolean; def compareTo(that: Version): Int",
        "java.lang.Comparable: not read"
      ),
      listed(inherited).toString
    )

  "an ancestor compiled by Scala 2.12 or older is named as not read" in:
    for
      classes <- testPath(scala213)
      library <- testPath("KOMETA_SCALA213_LIBRARY_JAR")
      older <- Path.run(Path.tempDir("kometa-classes"))
      _ <- Path.run((older / "kometa/scala213/Color.class").writeBytes(TestClassFiles.scala2(5, 0)))
      rgb <- looked("kometa.scala213.Rgb", classes)
      inherited <- Kyo.foreach(Chunk(older, classes)): colors =>
        Members.inherited(
          rgb.owners.head,
          "kometa.scala213.Rgb",
          module(colors, library),
          limit = 30,
          includeHidden = false
        )
    yield
      val notRead = inherited.map(_.collect { case Inherited.NotRead(parent) => parent })
      assert(notRead == Chunk(Chunk("kometa.scala213.Color"), Chunk.empty), inherited.map(listed).toString)

  "an ancestor is read from a later root when an earlier one holds only its package object" in:
    for
      classes <- testPath(scala213)
      library <- testPath("KOMETA_SCALA213_LIBRARY_JAR")
      packageObject <- Path.run(Path.tempDir("kometa-classes"))
      bytes <- Path.run((classes / "kometa/scala213/package.class").readBytes)
      _ <- Path.run((packageObject / "kometa/scala213/package.class").writeBytes(bytes))
      rgb <- looked("kometa.scala213.Rgb", classes)
      inherited <- Members.inherited(
        rgb.owners.head,
        "kometa.scala213.Rgb",
        module(packageObject, packageObject, library, classes),
        limit = 30,
        includeHidden = false
      )
    yield
      val notRead = inherited.collect { case Inherited.NotRead(parent) => parent }
      assert(notRead.isEmpty, listed(inherited).toString)

  private def own(variable: String, entry: String, name: String)(using
      Frame,
      AssertScope
  ): OwnMembers < (Sync & Abort[FileSystemException | ParseError]) =
    for
      root <- testPath(variable)
      file <- Tasty.read(root, entry)
      tasty = CompiledFile.Tasty(file.getOrElse(fail(s"$entry is missing")))
      own <- Abort.get(Members.own(tasty, name, includeHidden = false))
    yield own

  /** `name`'s own members, from the file `Lookup` finds for it in `roots`. */
  private def looked(name: String, roots: Path*)(using
      Frame,
      AssertScope
  ): OwnMembers < (Sync & Abort[FileSystemException | ParseError]) =
    Lookup
      .parent(name, module(roots*))
      .map: found =>
        Abort.get(Members.own(found.getOrElse(fail(s"$name is missing")).file, name, includeHidden = false))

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
    yield module(classes, library, kyoData)

  /** A module whose class folder is `roots`' first. */
  private def module(roots: Path*): ModuleClasspath =
    val module =
      Module(ModuleId("tasty"), ModuleName("tasty"), "tasty", Platform.Jvm, isSbtBuild = false, isTest = true)
    ModuleClasspath(module, roots.head, Chunk.from(roots))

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

  /** The inherited members named `name`, printed. */
  private def declarations(inherited: Chunk[Inherited], name: String): Chunk[String] =
    inherited.flatMap:
      case Inherited.From(_, _, _, members, _) => members.filter(_.name.show == name).map(Printer.member)
      case Inherited.NotRead(_)                => Chunk.empty

  /** The ancestors listing a member named `name`, once per member. */
  private def owning(inherited: Chunk[Inherited], name: String): Chunk[String] =
    inherited.flatMap:
      case Inherited.From(parent, _, _, members, _) => members.filter(_.name.show == name).map(_ => parent)
      case Inherited.NotRead(_)                     => Chunk.empty
end MembersTest
