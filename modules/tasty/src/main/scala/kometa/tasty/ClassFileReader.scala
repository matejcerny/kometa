package kometa.tasty

import java.nio.charset.StandardCharsets.UTF_8
import kometa.domain.ParseError
import kyo.*
import scala.annotation.tailrec
import scala.util.boundary.break

/** Reads class files' big-endian numbers, and Scala 2 signatures' numbers and strings, from `bytes`. */
final private[tasty] class ClassFileReader(bytes: Array[Byte])(using Malformed):
  private var current = 0

  def position: Int = current

  def atEnd: Boolean = current >= bytes.length

  def fail(message: String): Nothing = break(Left(ParseError(s"byte $current: $message")))

  def u1(): Int =
    if current >= bytes.length then fail("unexpected end of file")
    val value = bytes(current) & 0xff
    current += 1
    value

  def u2(): Int = (u1() << 8) | u1()

  def u4(): Int =
    val value = (u2() << 16) | u2()
    if value < 0 then fail("number too large")
    value

  def skip(count: Int): Unit = skipTo(end(count))

  def skipTo(target: Int): Unit =
    if target < current then fail(s"data runs past its end at byte $target")
    if target > bytes.length then fail("unexpected end of file")
    current = target

  /** A Scala 2 signature's natural number: base 128, big-endian, the high bit set on every digit but the last. */
  def nat(): Int =
    @tailrec def loop(value: Long): Int =
      val digit = u1()
      val next = (value << 7) | (digit & 0x7f)
      if next > Int.MaxValue then fail("number too large")
      if digit < 0x80 then next.toInt else loop(next)
    loop(0L)

  /** A [[nat]] of up to 63 bits, e.g. a Scala 2 symbol's flags. */
  def longNat(): Long =
    @tailrec def loop(value: Long, digits: Int): Long =
      val digit = u1()
      if digits == 9 then fail("number too large")
      val next = (value << 7) | (digit & 0x7f)
      if digit < 0x80 then next else loop(next, digits + 1)
    loop(0L, digits = 0)

  /** The bytes left as a signed big-endian number, e.g. a Scala 2 signature's constant. */
  def signedRest(): Long =
    val length = bytes.length - current
    if length > 8 then fail("number too large")
    val unsigned = Iterator.fill(length)(u1().toLong).foldLeft(0L)((value, byte) => value << 8 | byte)
    val unused = 64 - 8 * length
    unsigned << unused >> unused

  /** Where `length` bytes from here end. */
  def end(length: Int): Int =
    if length > bytes.length - current then fail(s"length $length runs past the end")
    current + length

  /** Reads a `nat` length and returns where the data it measures ends. */
  def lengthEnd(): Int = end(nat())

  def utf8(length: Int): String =
    val target = end(length)
    val text = String(bytes, current, length, UTF_8)
    current = target
    text

  def bytesTo(target: Int): Span[Byte] =
    val from = current
    skipTo(target)
    Span.fromUnsafe(bytes.slice(from, target))
end ClassFileReader
