package kometa.tasty

import kometa.domain.ParseError
import kometa.tasty.domain.*
import kyo.*
import scala.annotation.tailrec
import scala.util.boundary

/** Reads Scala 2 signatures ("pickles"): their version and their symbol table's entries. */
object Pickles:
  private val supportedMajor = 5

  /** Scala 2.13's minor version; 2.12 and older write 0. */
  private val scala213Minor = 2

  private val descriptors = Set("Lscala/reflect/ScalaSignature;", "Lscala/reflect/ScalaLongSignature;")

  private object EntryTag:
    inline val TermName = 1
    inline val TypeName = 2

  /** The signature in `file`'s `ScalaSignature` annotation, or in the parts of its `ScalaLongSignature`. */
  def read(file: ClassFile): Either[ParseError, Pickle] =
    for
      annotation <- file.annotations
        .find(annotation => descriptors.contains(annotation.descriptor))
        .toRight(ParseError("no ScalaSignature or ScalaLongSignature annotation"))
      parts = annotation.arguments.flatMap:
        case ("bytes", AnnotationValue.Text(bytes))    => Chunk(bytes)
        case ("bytes", AnnotationValue.Values(values)) => values.collect { case AnnotationValue.Text(bytes) => bytes }
        case _                                         => Chunk.empty
      pickle <- read(Span.fromUnsafe(decode(Array.concat(parts.map(_.toArrayUnsafe)*))))
    yield pickle

  /** A decoded signature of any 5.x version, which all lay out entries alike. */
  def read(bytes: Span[Byte]): Either[ParseError, Pickle] =
    boundary:
      val reader = ClassFileReader(bytes.toArrayUnsafe)
      val major = reader.nat()
      val minor = reader.nat()
      if major != supportedMajor then
        reader.fail(s"pickle version $major.$minor isn't supported, only $supportedMajor.x")
      Right(Pickle(major, minor, Chunk.from(Iterator.fill(reader.nat())(entry(reader)))))

  /** Whether Scala 2.13 or later wrote `pickle`; Scala 2.12 and older aren't supported. */
  def isSupported(pickle: Pickle): Boolean = pickle.minor >= scala213Minor

  private def entry(reader: ClassFileReader): PickleEntry =
    val tag = reader.u1()
    val end = reader.lengthEnd()
    tag match
      case EntryTag.TermName => PickleEntry.TermName(reader.utf8(end - reader.position))
      case EntryTag.TypeName => PickleEntry.TypeName(reader.utf8(end - reader.position))
      case _                 => PickleEntry.Other(tag, reader.bytesTo(end))

  /** Undoes Scala 2's `ByteCodecs.encode`: 7 bits a byte, low bits first, each plus 1, and 0 as `0xC0 0x80`. */
  private def decode(stored: Array[Byte]): Array[Byte] =
    val sevenBits = Array.ofDim[Int](stored.length)
    @tailrec def unshift(from: Int, count: Int): Int =
      if from >= stored.length then count
      else
        val zero = from + 1 < stored.length && (stored(from) & 0xff) == 0xc0 && (stored(from + 1) & 0xff) == 0x80
        sevenBits(count) = if zero then 0x7f else (stored(from) - 1) & 0x7f
        unshift(if zero then from + 2 else from + 1, count + 1)
    val count = unshift(from = 0, count = 0)
    Array.tabulate(count * 7 / 8): index =>
      val word = index * 8 / 7
      val offset = index * 8 % 7
      ((sevenBits(word) >> offset | sevenBits(word + 1) << (7 - offset)) & 0xff).toByte
end Pickles
