package kometa.tasty

import kometa.domain.ParseError
import kometa.tasty.domain.*
import kometa.tasty.domain.PickleEntry.{ TermName, TypeName }
import kyo.*
import kyo.test.*

class PicklesTest extends Test[Any]:
  private object Tag:
    val ClassSymbol = 6
    val ModuleSymbol = 7
    val ValueSymbol = 8

  "a short signature has its version, entries and names" in:
    read("kometa/scala213/Plain.class").map: pickle =>
      val names = storedNames(pickle)
      val tags = pickle.entries.collect { case PickleEntry.Other(tag, _) => tag }
      assert((pickle.major, pickle.minor) == (5, 2), pickle.toString)
      assert(Chunk("$colon$colon", "$u2192").forall(names.contains), names.toString)
      assert(Chunk("::", "→", "Plain", "Nested", "value").forall(names.map(Mangling.decode).contains), names.toString)
      assert(Chunk(Tag.ClassSymbol, Tag.ModuleSymbol, Tag.ValueSymbol).forall(tags.contains), tags.toString)

  "a long signature reads from its parts" in:
    read("kometa/scala213/LongSignature.class").map: pickle =>
      val names = storedNames(pickle)
      assert((pickle.major, pickle.minor) == (5, 2), pickle.entries.size.toString)
      assert(names.contains("text") && names.contains("long " * 12000), names.map(_.take(20)).toString)

  "a signature's zeros, stored as 0xC0 0x80, decode, in one part or several" in:
    val raw = Seq(5, 2, 1, 11, 2, 0xff, 0xff)
    val encoded = TestClassFiles.encode(raw)
    val (first, second) = encoded.splitAt(encoded.size / 2)
    val short = Pickles.read(signed("ScalaSignature", text(encoded)))
    val long = Pickles.read(signed("ScalaLongSignature", AnnotationValue.Values(Chunk(text(first), text(second)))))
    assert(encoded.containsSlice(Seq(0xc0, 0x80)), encoded.toString)
    Chunk(short, long).foreach: read =>
      val entries = read.map(_.entries.map(comparable))
      assert(entries == Right(Chunk((11, Seq[Byte](-1, -1)))), read.toString)

  "a class file without a signature annotation has no pickle" in:
    val read = Pickles.read(ClassFile(ClassKind.Scala2, Absent, Chunk.empty))
    assert(read == Left(ParseError("no ScalaSignature or ScalaLongSignature annotation")), read.toString)

  "entries are names or tagged bytes, with lengths of any size" in:
    val read = Pickles.read(
      pickle(5, 2, Seq(1, 3) ++ utf8("foo"), Seq(2, 6) ++ utf8("$colon"), Seq(6, 0x81, 0) ++ Seq.fill(128)(7))
    )
    val entries = read.map(_.entries.map(comparable))
    assert(entries == Right(Chunk(TermName("foo"), TypeName("$colon"), (6, Seq.fill[Byte](128)(7)))), read.toString)

  "any 5.x version reads; only 5.2 and later, Scala 2.13's, are supported" in:
    val versions = Chunk((5, 0), (5, 2), (5, 3)).map((major, minor) => Pickles.read(pickle(major, minor)))
    assert(
      versions == Chunk(0, 2, 3).map(minor => Right(Pickle(5, minor, Chunk.empty))),
      versions.toString
    )
    assert(versions.map(_.exists(Pickles.isSupported)) == Chunk(false, true, true), versions.toString)

  "another major version fails" in:
    val newer = Pickles.read(pickle(6, 0))
    assert(newer == Left(ParseError("byte 2: pickle version 6.0 isn't supported, only 5.x")), newer.toString)

  "a truncated signature fails" in:
    val read = Pickles.read(pickle(5, 2, Seq(1, 3) ++ utf8("foo").dropRight(1)))
    assert(read == Left(ParseError("byte 5: length 3 runs past the end")), read.toString)

  private def read(entry: String)(using Frame, AssertScope): Pickle < (Sync & Abort[FileSystemException]) =
    val variable = "KOMETA_SCALA213_CLASSES"
    for
      folder <- System.env[String](variable).map(_.fold(fail(s"$variable isn't set"))(Path(_)))
      bytes <- Path.runReadOnly((folder / entry).readBytes)
    yield ClassFiles.read(bytes).flatMap(Pickles.read).fold(error => fail(s"$entry: ${error.message}"), identity)

  /** `entry`, with an `Other`'s bytes as a `Seq`, which compares by value. */
  private def comparable(entry: PickleEntry): PickleEntry | (Int, Seq[Byte]) =
    entry match
      case PickleEntry.Other(tag, bytes) => (tag, bytes.toArray.toSeq)
      case name                          => name

  private def storedNames(pickle: Pickle): Chunk[String] =
    pickle.entries.collect:
      case TermName(stored) => stored
      case TypeName(stored) => stored

  /** A decoded signature with `entries`, each value below 128 so that a number is one byte. */
  private def pickle(major: Int, minor: Int, entries: Seq[Int]*): Span[Byte] =
    Span.fromUnsafe((Seq(major, minor, entries.size) ++ entries.flatten).map(_.toByte).toArray)

  private def utf8(text: String): Seq[Int] = text.map(_.toInt)

  private def signed(annotation: String, bytes: AnnotationValue): ClassFile =
    ClassFile(ClassKind.Scala2, Absent, Chunk(ClassAnnotation(s"Lscala/reflect/$annotation;", Chunk("bytes" -> bytes))))

  private def text(bytes: Seq[Int]): AnnotationValue =
    AnnotationValue.Text(Span.fromUnsafe(bytes.map(_.toByte).toArray))
end PicklesTest
