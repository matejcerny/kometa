package kometa.tasty

import java.nio.charset.StandardCharsets.UTF_8
import kometa.domain.ParseError
import kometa.tasty.domain.*
import kyo.*
import scala.annotation.tailrec
import scala.util.boundary

/** Reads the parts of class files that tell Scala 2 from Scala 3 and hold Scala 2's signature. */
object ClassFiles:
  private val magic = Chunk(0xca, 0xfe, 0xba, 0xbe)
  private val utf8Tag = 1

  /** Constant pool entries' sizes after their tag, by tag, except UTF-8's. */
  private val constantSizes: Map[Int, Int] =
    Map(
      3 -> 4, // Integer
      4 -> 4, // Float
      5 -> 8, // Long
      6 -> 8, // Double
      7 -> 2, // Class
      8 -> 2, // String
      9 -> 4, // Fieldref
      10 -> 4, // Methodref
      11 -> 4, // InterfaceMethodref
      12 -> 4, // NameAndType
      15 -> 3, // MethodHandle
      16 -> 2, // MethodType
      17 -> 4, // Dynamic
      18 -> 4, // InvokeDynamic
      19 -> 2, // Module
      20 -> 2 // Package
    )

  /** Long and Double, which take two constant pool slots. */
  private val wideTags = Set(5, 6)

  def read(bytes: Span[Byte]): Either[ParseError, ClassFile] =
    boundary:
      val reader = ClassFileReader(bytes.toArrayUnsafe)
      if !magic.forall(_ == reader.u1()) then reader.fail("not a class file")
      reader.skip(4) // the version
      val texts = this.texts(reader)
      reader.skip(6) // access flags, this class and superclass
      reader.skip(2 * reader.u2()) // interfaces
      for _ <- 1 to 2; _ <- 1 to reader.u2() do // fields, then methods
        reader.skip(6) // access flags, name and descriptor
        for _ <- 1 to reader.u2() do
          reader.skip(2) // the attribute's name
          reader.skip(reader.u4())
      Right(attributes(reader, texts))

  /** The constant pool's UTF-8 entries by index, as stored. */
  private def texts(reader: ClassFileReader): Map[Int, Span[Byte]] =
    val count = reader.u2()
    @tailrec def loop(index: Int, texts: Map[Int, Span[Byte]]): Map[Int, Span[Byte]] =
      if index >= count then texts
      else
        val tag = reader.u1()
        if tag == utf8Tag then loop(index + 1, texts.updated(index, reader.bytesTo(reader.end(reader.u2()))))
        else
          reader.skip(constantSizes.getOrElse(tag, reader.fail(s"unknown constant tag $tag")))
          loop(if wideTags.contains(tag) then index + 2 else index + 1, texts)
    loop(1, Map.empty)

  private def attributes(reader: ClassFileReader, texts: Map[Int, Span[Byte]]): ClassFile =
    var names = Set.empty[String]
    var sourceFile: Maybe[String] = Absent
    var annotations = Chunk.empty[ClassAnnotation]
    for _ <- 1 to reader.u2() do
      val name = text(reader, texts)
      val end = reader.end(reader.u4())
      name match
        case "SourceFile"                => sourceFile = Present(text(reader, texts))
        case "RuntimeVisibleAnnotations" => annotations = repeat(reader)(annotation(reader, texts))
        case _                           => ()
      reader.skipTo(end)
      names += name
    val kind =
      if names.contains("ScalaSig") then ClassKind.Scala2
      else if names.contains("TASTY") then ClassKind.Scala3
      else if names.contains("Scala") then ClassKind.ScalaArtifact
      else ClassKind.Other
    ClassFile(kind, sourceFile, annotations)
  end attributes

  private def annotation(reader: ClassFileReader, texts: Map[Int, Span[Byte]]): ClassAnnotation =
    val descriptor = text(reader, texts)
    ClassAnnotation(descriptor, repeat(reader)(text(reader, texts) -> value(reader, texts)))

  private def value(reader: ClassFileReader, texts: Map[Int, Span[Byte]]): AnnotationValue =
    reader.u1().toChar match
      case 's' => AnnotationValue.Text(stored(reader, texts))
      case '[' => AnnotationValue.Values(repeat(reader)(value(reader, texts)))
      case '@' =>
        annotation(reader, texts)
        AnnotationValue.Other('@')
      case 'e' =>
        reader.skip(4) // the enum's type and constant
        AnnotationValue.Other('e')
      case tag =>
        reader.skip(2) // the constant
        AnnotationValue.Other(tag)

  /** As many values as the count that comes first. */
  private def repeat[A](reader: ClassFileReader)(read: => A): Chunk[A] = Chunk.from(Iterator.fill(reader.u2())(read))

  private def text(reader: ClassFileReader, texts: Map[Int, Span[Byte]]): String =
    String(stored(reader, texts).toArrayUnsafe, UTF_8)

  /** The UTF-8 constant at the index that comes next, as stored. */
  private def stored(reader: ClassFileReader, texts: Map[Int, Span[Byte]]): Span[Byte] =
    val index = reader.u2()
    texts.getOrElse(index, reader.fail(s"constant $index isn't UTF-8"))
end ClassFiles
