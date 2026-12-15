package kometa.tasty

import java.nio.charset.StandardCharsets.UTF_8
import kometa.domain.ParseError
import kometa.tasty.domain.*
import kyo.*
import kyo.test.*

class TastyTest extends Test[Any]:
  "a class folder's file has its header, names and sections" in:
    for
      classes <- testPath("KOMETA_CORE_CLASSES")
      file <- Tasty.read(classes, "kometa/domain/Definition.tasty")
    yield
      val read = file.getOrElse(fail("Definition.tasty is missing"))
      val names = read.names.map(_.show)
      assert(read.header.major == 28 && read.header.experimental == 0, read.header.toString)
      assert(read.header.tooling.startsWith("Scala 3."), read.header.toString)
      assert(Chunk("kometa.domain", "Definition", "copy$default$1").forall(names.contains), names.mkString("\n"))
      assert(!names.contains("copy$default$6"), names.mkString("\n"))
      assert(!read.names.exists(_.isInstanceOf[Name.Unknown]), names.mkString("\n"))
      assert(read.sections.map(_.name) == Chunk("ASTs", "Positions", "Comments", "Attributes"), read.sections.toString)
      assert(read.sections.forall(_.bytes.nonEmpty), read.sections.toString)

  "a jar's file has its header, names and sections" in:
    for
      jar <- testPath("KOMETA_KYO_DATA_JAR")
      file <- Tasty.read(jar, "kyo/Chunk.tasty")
    yield
      val read = file.getOrElse(fail("kyo/Chunk.tasty is missing"))
      val names = read.names.map(_.show)
      assert(read.header.major == 28, read.header.toString)
      assert(Chunk("kyo", "Chunk", "Indexed").forall(names.contains), names.mkString("\n"))
      assert(!read.names.exists(_.isInstanceOf[Name.Unknown]), names.mkString("\n"))
      assert(read.sections.map(_.name).take(2) == Chunk("ASTs", "Positions"), read.sections.toString)

  "a folder or jar without the file has none" in:
    for
      classes <- testPath("KOMETA_CORE_CLASSES")
      jar <- testPath("KOMETA_KYO_DATA_JAR")
      inFolder <- Tasty.read(classes, "kometa/domain/Missing.tasty")
      inJar <- Tasty.read(jar, "kyo/Missing.tasty")
    yield assert(inFolder.isEmpty && inJar.isEmpty, (inFolder, inJar).toString)

  "a missing jar fails" in:
    for
      missing <- Path.run(Path.tempDir("kometa").map(_ / "missing.jar"))
      result <- Abort.run[FileSystemException | ParseError](Tasty.read(missing, "kyo/Chunk.tasty"))
    yield assert(result.isFailure, result.toString)

  "any 28.x version reads, experimental too" in:
    val read = Tasty.read(tasty(minor = 99, experimental = 3))
    assert(read.map(_.header) == Right(TastyHeader(28, 99, 3, "Test")), read.toString)

  "another major version or another format fails" in:
    val older = Tasty.read(tasty(major = 27))
    val notTasty = Tasty.read(Span.fromUnsafe("PK\u0003\u0004 a zip".getBytes(UTF_8)))
    assert(older == Left(ParseError("byte 5: TASTy 27.x isn't supported, only 28.x")), older.toString)
    assert(notTasty == Left(ParseError("byte 1: not a TASTy file")), notTasty.toString)

  "names refer to earlier names" in:
    val names = Seq(
      utf8Name("kometa"),
      utf8Name("tasty"),
      entry(2, 0, 1), // kometa.tasty
      entry(23, 1), // tasty$
      entry(11, 1, 2), // tasty$default$3
      entry(10, 0, 4, 1), // tasty$4, separator `kometa`, here for brevity
      entry(63, 1, 2, signed(-1), signed(0)) // tasty[1 type parameter](kometa): kometa.tasty
    )
    val read = Tasty.read(tasty(names = names))
    val shown = read.map(_.names.map(_.show))
    assert(
      shown == Right(Chunk("kometa", "tasty", "kometa.tasty", "tasty$", "tasty$default$3", "tastykometa4", "tasty")),
      read.toString
    )
    val signedName = read.map(_.names.last)
    val expected = Name.Signed(
      Name.Simple("tasty"),
      target = Name.Simple("tasty"),
      result = Name.Qualified(Name.Simple("kometa"), Name.Simple("tasty")),
      Chunk(ParamSig.TypeParameters(1), ParamSig.Term(Name.Simple("kometa")))
    )
    assert(signedName == Right(expected), signedName.toString)

  "an unknown name tag reads as `?`, and the names after it still read" in:
    val read = Tasty.read(tasty(names = Seq(entry(99, 1, 2, 3), utf8Name("after"))))
    assert(read.map(_.names) == Right(Chunk(Name.Unknown(99), Name.Simple("after"))), read.toString)
    assert(read.map(_.names.head.show) == Right("?"), read.toString)

  "a reference to a later name fails" in:
    val read = Tasty.read(tasty(names = Seq(entry(2, 0, 1), utf8Name("later"))))
    assert(read == Left(ParseError("byte 32: name 0 isn't in the table")), read.toString)

  "sections are named from the name table" in:
    val read = Tasty.read(tasty(names = Seq(utf8Name("ASTs")), sections = Seq(nat(0), nat(2), 7, 8)))
    val sections = read.map(_.sections.map(section => (section.name, section.bytes.toArray.toSeq)))
    assert(sections == Right(Chunk(("ASTs", Seq[Byte](7, 8)))), read.toString)

  "a truncated file fails" in:
    val bytes = tasty(names = Seq(utf8Name("ASTs")), sections = Seq(nat(0), nat(2), 7, 8))
    val truncated = Tasty.read(Span.fromUnsafe(bytes.toArrayUnsafe.dropRight(1)))
    val inUuid = Tasty.read(Span.fromUnsafe(bytes.toArrayUnsafe.take(20)))
    assert(truncated == Left(ParseError("byte 37: length 2 runs past the end")), truncated.toString)
    assert(inUuid == Left(ParseError("byte 12: unexpected end of file")), inUuid.toString)

  private def testPath(variable: String)(using Frame, AssertScope): Path < Sync =
    System.env[String](variable).map(_.fold(fail(s"$variable isn't set"))(Path(_)))

  /** A TASTy file holding `names` and `sections`, each value below 128 so that a number is one byte. */
  private def tasty(
      major: Int = 28,
      minor: Int = 9,
      experimental: Int = 0,
      names: Seq[Seq[Int]] = Nil,
      sections: Seq[Int] = Nil
  ): Span[Byte] =
    val nameTable = names.flatten
    val header = Seq(0x5c, 0xa1, 0xab, 0x1f, nat(major), nat(minor), nat(experimental)) ++ utf8("Test")
    val bytes = header ++ Seq.fill(16)(0) ++ (nat(nameTable.size) +: nameTable) ++ sections
    Span.fromUnsafe(bytes.map(_.toByte).toArray)

  private def nat(value: Int): Int = value | 0x80

  /** A one-digit signed number. */
  private def signed(value: Int): Int = value & 0x7f | 0x80

  private def utf8(text: String): Seq[Int] = nat(text.length) +: text.map(_.toInt)

  private def utf8Name(text: String): Seq[Int] = 1 +: utf8(text)

  private def entry(tag: Int, references: Int*): Seq[Int] =
    Seq(tag, nat(references.size)) ++ references.map(reference =>
      if reference >= 0x80 then reference else nat(reference)
    )
end TastyTest
