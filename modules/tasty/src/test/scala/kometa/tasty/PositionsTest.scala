package kometa.tasty

import kometa.domain.ParseError
import kometa.tasty.domain.*
import kyo.*
import kyo.test.*

/** Lines, source paths and flags of `fixture.Located`'s members. */
class PositionsTest extends Test[Any]:
  "members have their name's 1-based line" in:
    located.map: file =>
      val (located, companion) = classes(file)
      val lines = Chunk(
        located.line -> 4,
        member(located, "name").line -> 4,
        member(located, "plain").line -> 5,
        member(located, "old").line -> 8,
        member(located, "older").line -> 11,
        member(located, "withDefault").line -> 19,
        companion.line -> 22,
        member(companion, "make").line -> 23
      )
      assert(lines.forall((line, expected) => line.map(_.value) == Present(expected)), lines.toString)

  "the source path reads from the Attributes section, and without it from `@SourceFile`" in:
    for
      file <- located
      kyoData <- testPath("KOMETA_KYO_DATA_JAR")
      chunk <- Tasty.read(kyoData, "kyo/Chunk.tasty")
    yield
      val path = Right(Present("modules/tasty/src/test/scala/kometa/tasty/fixture/Located.scala"))
      val chunkPath = Present(Right(Present("kyo-data/shared/src/main/scala/kyo/Chunk.scala")))
      // Scala 3.10 no longer writes `@SourceFile`, so the fallback reads kyo's older TASTy.
      val beforeScala34 = chunk.map(file => file.copy(sections = file.sections.filterNot(_.name == "Attributes")))
      assert(Definitions.sourcePath(file) == path)
      assert(chunk.map(Definitions.sourcePath) == chunkPath)
      assert(beforeScala34.map(Definitions.sourcePath) == chunkPath, beforeScala34.map(Definitions.sourcePath).toString)

  "`@deprecated` tags a member, by full or simple name" in:
    located.map: file =>
      val (located, _) = classes(file)
      assert(member(located, "old").modifiers == Set(Modifier.Deprecated))
      assert(member(located, "older").modifiers == Set(Modifier.Deprecated))
      assert(member(located, "plain").modifiers.isEmpty)

  "the owner filter's flags read: synthetic, private, `private[x]` and protected" in:
    located.map: file =>
      val (located, companion) = classes(file)
      def modifiers(owner: Member.Class, name: String): Set[Modifier] = member(owner, name).modifiers
      val synthetic = Chunk("copy", "copy$default$1", "_1", "equals", "hashCode", "productElement")
      val defaultGetter = Name.DefaultGetter(Name.Simple("withDefault"), index = 0)
      assert(synthetic.forall(modifiers(located, _).contains(Modifier.Synthetic)))
      assert(Chunk("apply", "unapply", "writeReplace").forall(modifiers(companion, _).contains(Modifier.Synthetic)))
      assert(!modifiers(located, "<init>").contains(Modifier.Synthetic))
      assert(located.members.exists(member => member.name == defaultGetter && member.modifiers.isEmpty))
      assert(modifiers(located, "secret") == Set(Modifier.Private, Modifier.CaseAccessor))
      assert(modifiers(located, "qualified") == Set(Modifier.Private, Modifier.Qualified))
      assert(modifiers(located, "hidden") == Set(Modifier.Private, Modifier.Local))
      assert(modifiers(located, "guarded") == Set(Modifier.Protected))

  private def located(using Frame, AssertScope): TastyFile < (Sync & Abort[FileSystemException | ParseError]) =
    for
      classes <- testPath("KOMETA_TASTY_TEST_CLASSES")
      file <- Tasty.read(classes, "kometa/tasty/fixture/Located.tasty")
    yield file.getOrElse(fail("Located.tasty is missing"))

  /** `Located` and its companion's class. */
  private def classes(file: TastyFile)(using AssertScope): (Member.Class, Member.Class) =
    val members = Definitions.read(file).fold(error => fail(error.message), _.flatMap(_.members))
    def named(name: Name): Member.Class =
      members.collectFirst { case found: Member.Class if found.name == name => found }.getOrElse(fail(s"no $name"))
    (named(Name.Simple("Located")), named(Name.ObjectClass(Name.Simple("Located"))))

  private def member(owner: Member.Class, name: String)(using AssertScope): Member =
    owner.members.find(_.name.show == name).getOrElse(fail(s"${owner.name.show} has no $name"))

  private def testPath(variable: String)(using Frame, AssertScope): Path < Sync =
    System.env[String](variable).map(_.fold(fail(s"$variable isn't set"))(Path(_)))
end PositionsTest
