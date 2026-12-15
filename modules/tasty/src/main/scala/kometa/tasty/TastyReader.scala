package kometa.tasty

import java.nio.charset.StandardCharsets.UTF_8
import kometa.domain.ParseError
import kyo.*
import scala.annotation.tailrec
import scala.util.boundary
import scala.util.boundary.break

/** Where reading a malformed file stops. */
private[tasty] type Malformed = boundary.Label[Left[ParseError, Nothing]]

/** Reads TASTy's numbers and strings from `bytes`, up to `end`. */
final private[tasty] class TastyReader(bytes: Array[Byte], start: Int, end: Int)(using Malformed):
  private var current = start

  def position: Int = current

  def atEnd: Boolean = current >= end

  def fail(message: String): Nothing = break(Left(ParseError(s"byte $current: $message")))

  def byte(): Int =
    if atEnd then fail("unexpected end of file")
    val value = bytes(current) & 0xff
    current += 1
    value

  /** The next byte, left unread. */
  def peek(): Int =
    if atEnd then fail("unexpected end of file")
    bytes(current) & 0xff

  def skipByte(): Unit = skipTo(current + 1)

  /** Skips a number of any size. */
  def skipNumber(): Unit =
    while byte() < 0x80 do ()

  /** A natural number: base 128, big-endian, the last digit's high bit set. */
  def nat(): Int =
    @tailrec def loop(value: Long): Int =
      val digit = byte()
      val next = (value << 7) | (digit & 0x7f)
      if next > Int.MaxValue then fail("number too large")
      if digit >= 0x80 then next.toInt else loop(next)
    loop(0L)

  /** A two's complement number with `nat`'s digits. */
  def longInt(): Long =
    @tailrec def loop(value: Long, digits: Int): Long =
      val digit = byte()
      val next = (value << 7) | (digit & 0x7f)
      if digit < 0x80 then loop(next, digits + 1)
      else
        val unusedBits = 64 - 7 * digits
        if unusedBits > 0 then next << unusedBits >> unusedBits else next
    loop(0L, digits = 1)

  def int(): Int =
    val value = longInt()
    if !value.isValidInt then fail("number too large")
    value.toInt

  /** Reads a length and returns where the data it measures ends. */
  def lengthEnd(): Int =
    val length = nat()
    if length > end - current then fail(s"length $length runs past the end")
    current + length

  def skipTo(target: Int): Unit =
    if target < current then fail(s"data runs past its end at byte $target")
    if target > end then fail("unexpected end of file")
    current = target

  def utf8(length: Int): String =
    val target = current + length
    if length > end - current then fail(s"length $length runs past the end")
    val text = String(bytes, current, length, UTF_8)
    current = target
    text

  def bytesTo(target: Int): Span[Byte] =
    val from = current
    skipTo(target)
    Span.fromUnsafe(bytes.slice(from, target))
end TastyReader
