package kometa.tasty

import kyo.*

/** Hand-made class files. */
object TestClassFiles:
  /** A class file whose `ScalaSignature` annotation holds a signature of version `major.minor` without entries. */
  def scala2(major: Int, minor: Int): Span[Byte] =
    val texts = Seq("ScalaSig", "RuntimeVisibleAnnotations", "Lscala/reflect/ScalaSignature;", "bytes")
      .map(_.map(_.toInt)) :+ encode(Seq(major, minor, 0))
    val constants = texts.flatMap(text => 1 +: (u2(text.size) ++ text))
    // Access flags, this class and superclass, then no interfaces, fields or methods.
    val members = Seq(0, 0x21, 0, 1, 0, 0) ++ Seq.fill(6)(0)
    // `ScalaSignature(bytes = <the last constant>)`
    val annotations = u2(1) ++ u2(3) ++ u2(1) ++ u2(4) ++ Seq('s'.toInt) ++ u2(texts.size)
    val attributes = u2(2) ++ u2(1) ++ u4(0) ++ u2(2) ++ u4(annotations.size) ++ annotations
    val bytes = Seq(0xca, 0xfe, 0xba, 0xbe, 0, 0, 0, 52) ++ u2(texts.size + 1) ++ constants ++ members ++ attributes
    Span.fromUnsafe(bytes.map(_.toByte).toArray)

  /** As Scala 2 stores a signature: 7 bits a byte, least significant first, each plus 1, and 0 as `0xC0 0x80`. */
  def encode(bytes: Seq[Int]): Seq[Int] =
    val bits = bytes.flatMap(byte => (0 until 8).map(bit => (byte >> bit) & 1))
    val sevenBits = bits.grouped(7).map(_.zipWithIndex.map((bit, index) => bit << index).sum).toSeq
    sevenBits.flatMap(value => if value == 0x7f then Seq(0xc0, 0x80) else Seq(value + 1))

  private def u2(value: Int): Seq[Int] = Seq(value >> 8 & 0xff, value & 0xff)

  private def u4(value: Int): Seq[Int] = u2(value >> 16) ++ u2(value)
end TestClassFiles
