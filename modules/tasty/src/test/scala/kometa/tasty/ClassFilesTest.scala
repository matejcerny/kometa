package kometa.tasty

import kometa.domain.ParseError
import kometa.tasty.domain.*
import kyo.*
import kyo.test.*

class ClassFilesTest extends Test[Any]:
  private val scala2 = "KOMETA_SCALA213_CLASSES"

  "a Scala 2 class holds its short signature" in:
    read(scala2, "kometa/scala213/Plain.class").map: file =>
      assert(file.kind == ClassKind.Scala2, file.toString)
      assert(file.sourceFile == Present("Plain.scala"), file.toString)
      val signature = file.annotations.filter(_.descriptor == "Lscala/reflect/ScalaSignature;").map(_.arguments) match
        case Chunk(Chunk(("bytes", AnnotationValue.Text(bytes)))) => Present(bytes)
        case _                                                    => Absent
      assert(signature.exists(_.nonEmpty), file.annotations.toString)

  "a Scala 2 class with a big signature holds it in parts" in:
    read(scala2, "kometa/scala213/LongSignature.class").map: file =>
      assert(file.kind == ClassKind.Scala2, file.toString)
      val parts = file.annotations.filter(_.descriptor == "Lscala/reflect/ScalaLongSignature;").map(_.arguments) match
        case Chunk(Chunk(("bytes", AnnotationValue.Values(parts)))) => parts
        case _                                                      => Chunk.empty
      assert(parts.size > 1 && parts.forall(_.isInstanceOf[AnnotationValue.Text]), file.annotations.toString)

  "a Scala 2 object's and nested class's own files hold no signature" in:
    for
      module <- read(scala2, "kometa/scala213/Plain$.class")
      nested <- read(scala2, "kometa/scala213/Plain$Nested.class")
    yield
      assert(
        module.kind == ClassKind.ScalaArtifact && nested.kind == ClassKind.ScalaArtifact,
        (module, nested).toString
      )
      assert(module.sourceFile == Present("Plain.scala"), module.toString)

  "a Scala 3 class is marked as such, its object's file as an artifact" in:
    for
      tasty <- read("KOMETA_CORE_CLASSES", "kometa/domain/Definition.class")
      module <- read("KOMETA_CORE_CLASSES", "kometa/domain/Definition$.class")
    yield
      assert(tasty.kind == ClassKind.Scala3, tasty.toString)
      assert(tasty.sourceFile == Present("Definition.scala"), tasty.toString)
      assert(module.kind == ClassKind.ScalaArtifact, module.toString)

  "a class file without Scala attributes is another kind" in:
    val read = ClassFiles.read(classFile(constants = Seq(1, 0, 1, 'X')))
    assert(read == Right(ClassFile(ClassKind.Other, Absent, Chunk.empty)), read.toString)

  "another format fails" in:
    val notClass = ClassFiles.read(Span.fromUnsafe(Array[Byte](0x50, 0x4b, 3, 4)))
    assert(notClass == Left(ParseError("byte 1: not a class file")), notClass.toString)

  "an unknown constant or a truncated file fails" in:
    val unknown = ClassFiles.read(classFile(constants = Seq(99)))
    val truncated = ClassFiles.read(Span.fromUnsafe(classFile().toArrayUnsafe.dropRight(1)))
    assert(unknown == Left(ParseError("byte 11: unknown constant tag 99")), unknown.toString)
    assert(truncated == Left(ParseError("byte 27: unexpected end of file")), truncated.toString)

  private def read(variable: String, entry: String)(using
      Frame,
      AssertScope
  ): ClassFile < (Sync & Abort[FileSystemException]) =
    for
      folder <- System.env[String](variable).map(_.fold(fail(s"$variable isn't set"))(Path(_)))
      bytes <- Path.runReadOnly((folder / entry).readBytes)
    yield ClassFiles.read(bytes).fold(error => fail(s"$entry: ${error.message}"), identity)

  /** A class file with one constant, `constants`, and no members or attributes. */
  private def classFile(constants: Seq[Int] = Seq(1, 0, 1, 'X')): Span[Byte] =
    val header = Seq(0xca, 0xfe, 0xba, 0xbe, 0, 0, 0, 65, 0, 2)
    // Access flags, this class, superclass, then no interfaces, fields, methods or attributes.
    val rest = Seq(0, 0x21, 0, 1, 0, 0) ++ Seq.fill(8)(0)
    Span.fromUnsafe((header ++ constants ++ rest).map(_.toByte).toArray)
end ClassFilesTest
