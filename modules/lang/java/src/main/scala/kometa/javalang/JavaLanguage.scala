package kometa.javalang

import kometa.*
import kometa.domain.*
import kyo.*
import scala.annotation.tailrec
import scala.collection.Searching.{ Found, InsertionPoint }
import scala.collection.mutable.ArrayBuffer

/** Java sources, outlined from their tokens and brackets. */
object JavaLanguage extends LanguageModule:
  def handles(path: Path): Boolean = path.name.exists(_.endsWith(".java"))

  def outline(path: Path, text: String): Chunk[Definition] < Abort[ParseError] =
    Abort.get(outline(Location.Workspace(path), text))

  def outline(location: Location, text: String): Either[ParseError, Chunk[Definition]] =
    val source = Source(text)
    for
      tokens <- source.tokens
      closers <- source.closers(tokens)
    yield Chunk.from(Outliner(location, tokens, closers).definitions)

  /** A word, symbol or literal at offsets `start` until `end`. */
  private final case class Token(text: String, start: Int, end: Int, line: Int)

  private val closing = Map("(" -> ")", "[" -> "]", "{" -> "}")

  /** @param raw
    *   the file's text, before decoding its Unicode escapes
    */
  private final class Source(raw: String):
    private val lineStarts = 0 +: raw.indices.filter(raw(_) == '\n').map(_ + 1)
    private val (text, rawOffsets) = decodeEscapes(raw)

    /** The text's tokens, without whitespace and comments. */
    def tokens: Either[ParseError, IndexedSeq[Token]] =
      val tokens = ArrayBuffer.empty[Token]
      @tailrec def loop(offset: Int): Either[ParseError, IndexedSeq[Token]] =
        if offset >= text.length then Right(tokens.toIndexedSeq)
        else if text(offset).isWhitespace then loop(offset + 1)
        else if text.startsWith("//", offset) then
          loop(text.indexOf('\n', offset) match
            case -1      => text.length
            case newline => newline)
        else if text.startsWith("/*", offset) then
          text.indexOf("*/", offset + 2) match
            case -1    => Left(error(rawOffsets(offset), "unclosed comment"))
            case close => loop(close + 2)
        else
          tokenEnd(offset) match
            case Left(failure) => Left(failure)
            case Right(end)    =>
              tokens += Token(
                text.substring(offset, end),
                rawOffsets(offset),
                rawOffsets(end),
                lineOf(rawOffsets(offset))
              )
              loop(end)
      loop(offset = 0)
    end tokens

    /** Each opening bracket's index mapped to its closing bracket's; other indexes hold -1. */
    def closers(tokens: IndexedSeq[Token]): Either[ParseError, IArray[Int]] =
      val closers = Array.fill(tokens.length)(-1)
      @tailrec def loop(index: Int, open: List[Int]): Either[ParseError, IArray[Int]] =
        if index >= tokens.length then
          open match
            case opener :: _ => Left(error(tokens(opener).start, s"unclosed `${tokens(opener).text}`"))
            case Nil         => Right(IArray.unsafeFromArray(closers))
        else
          tokens(index).text match
            case "(" | "[" | "{"            => loop(index + 1, index :: open)
            case closer @ (")" | "]" | "}") =>
              open match
                case opener :: rest if closing(tokens(opener).text) == closer =>
                  closers(opener) = index
                  loop(index + 1, rest)
                case _ => Left(error(tokens(index).start, s"unmatched `$closer`"))
            case _ => loop(index + 1, open)
      loop(index = 0, open = Nil)
    end closers

    private def tokenEnd(offset: Int): Either[ParseError, Int] =
      val char = text(offset)
      if text.startsWith("\"\"\"", offset) then textBlockEnd(offset, offset + 3)
      else if char == '"' then quotedEnd(offset, offset + 1, "string literal")
      else if char == '\'' then quotedEnd(offset, offset + 1, "character literal")
      else if isWordChar(char) then
        Right(text.indexWhere(!isWordChar(_), offset) match
          case -1  => text.length
          case end => end)
      else Right(offset + 1)

    /** The end of the string or character literal at `start`, which ends on its line. */
    @tailrec private def quotedEnd(start: Int, index: Int, literal: String): Either[ParseError, Int] =
      if index >= text.length || text(index) == '\n' then Left(error(rawOffsets(start), s"unclosed $literal"))
      else if text(index) == text(start) then Right(index + 1)
      else quotedEnd(start, index + (if text(index) == '\\' then 2 else 1), literal)

    @tailrec private def textBlockEnd(start: Int, index: Int): Either[ParseError, Int] =
      if index >= text.length then Left(error(rawOffsets(start), "unclosed text block"))
      else if text.startsWith("\"\"\"", index) then Right(index + 3)
      else textBlockEnd(start, index + (if text(index) == '\\' then 2 else 1))

    private def lineOf(rawOffset: Int): Int = lineStarts.search(rawOffset) match
      case Found(index)          => index + 1
      case InsertionPoint(index) => index

    private def error(rawOffset: Int, message: String): ParseError =
      val line = lineOf(rawOffset)
      ParseError(s"$line:${rawOffset - lineStarts(line - 1) + 1}: $message")
  end Source

  /** The text with its Unicode escapes decoded (JLS §3.3), and each decoded offset's raw offset, up to its length. */
  private def decodeEscapes(raw: String): (String, Int => Int) =
    if !raw.contains("\\u") then (raw, identity)
    else
      val decoded = StringBuilder()
      val rawOffsets = ArrayBuffer.empty[Int]
      // Like javac (JDK-8269150): a backslash after an unpaired raw backslash starts no escape.
      @tailrec def loop(index: Int, wasBackslash: Boolean, wasEscape: Boolean): Unit =
        if index < raw.length then
          rawOffsets += index
          val mayEscape = raw(index) == '\\' && (!wasBackslash || wasEscape)
          (if mayEscape then escapeEnd(raw, index) else Absent) match
            case Present(end) =>
              val character = Integer.parseInt(raw.substring(end - 4, end), 16).toChar
              decoded += character
              loop(end, wasBackslash = character == '\\' && !wasBackslash, wasEscape = true)
            case Absent =>
              decoded += raw(index)
              loop(index + 1, wasBackslash = mayEscape && !wasBackslash, wasEscape = false)
      loop(index = 0, wasBackslash = false, wasEscape = false)
      rawOffsets += raw.length
      val offsets = rawOffsets.toArray
      (decoded.toString, offsets(_))

  /** Just after the Unicode escape at `index`, which may repeat its `u`. */
  private def escapeEnd(raw: String, index: Int): Maybe[Int] =
    if raw(index) != '\\' then Absent
    else
      val digits = raw.indexWhere(_ != 'u', index + 1)
      val end = digits + 4
      def hex: Boolean = (digits until end).forall(digit => hexDigits.contains(raw(digit)))
      Maybe.when(digits > index + 1 && end <= raw.length && hex)(end)

  private val hexDigits = "0123456789abcdefABCDEF"

  private def isWordChar(char: Char): Boolean = char.isLetterOrDigit || char == '_' || char == '$'

  private val modifierWords = Set(
    "public",
    "protected",
    "private",
    "static",
    "abstract",
    "final",
    "strictfp",
    "sealed",
    "default",
    "synchronized",
    "native",
    "transient",
    "volatile"
  )

  /** @param closers
    *   each opening bracket's index mapped to its closing bracket's
    */
  private final class Outliner(location: Location, tokens: IndexedSeq[Token], closers: IArray[Int]):
    def definitions: List[Definition] =
      @tailrec def loop(start: Int, packageName: String, found: List[Definition]): List[Definition] =
        if start >= tokens.length then found.reverse
        else
          val end = terminator(start, tokens.length)
          val (modifiers, keyword) = this.modifiers(start, end, kept = Nil)
          if text(keyword) == "package" then loop(after(end), (keyword + 1 until end).map(text).mkString, found)
          else
            loop(
              after(end),
              packageName,
              typeDefinitions(packageName, start, modifiers, keyword, end).reverse ::: found
            )
      loop(start = 0, packageName = "", found = Nil)

    /** The type declared by tokens `start` until its body's `{` at `end`, with its members. */
    private def typeDefinitions(
        owner: String,
        start: Int,
        modifiers: List[String],
        keyword: Int,
        end: Int
    ): List[Definition] =
      declaredType(keyword) match
        case Present((kind, name)) if name < end && text(end) == "{" && isIdentifier(text(name)) =>
          val qualified = qualify(owner, text(name))
          val close = closers(end)
          val (constants, body) =
            if kind == Kind.Enum then this.constants(qualified, end + 1, close, found = Nil) else (Nil, end + 1)
          definition(owner, kind, name, start, close, signature(modifiers, keyword, end)) ::
            constants ::: members(qualified, kind, body, close)
        case _ => Nil

    /** The kind of type declared from `keyword`, and its name's index. */
    private def declaredType(keyword: Int): Maybe[(Kind, Int)] = text(keyword) match
      case "class"                                 => Present((Kind.Class, keyword + 1))
      case "interface"                             => Present((Kind.Trait, keyword + 1))
      case "enum"                                  => Present((Kind.Enum, keyword + 1))
      case "@" if text(keyword + 1) == "interface" => Present((Kind.Trait, keyword + 2))
      case "record" if isIdentifier(text(keyword + 1)) && Set("(", "<")(text(keyword + 2)) =>
        Present((Kind.Class, keyword + 1))
      case _ => Absent

    /** The members declared in tokens `from` until `until`, the body of a type of kind `ownerKind`. */
    private def members(owner: String, ownerKind: Kind, from: Int, until: Int): List[Definition] =
      @tailrec def loop(start: Int, found: List[Definition]): List[Definition] =
        if start >= until then found.reverse
        else
          val (modifiers, keyword) = this.modifiers(start, until, kept = Nil)
          val (declared, next) = member(owner, ownerKind, start, modifiers, keyword, until)
          loop(next, declared.reverse ::: found)
      loop(from, found = Nil)

    /** The definitions declared by the member at `start`, and the index after it. */
    private def member(
        owner: String,
        ownerKind: Kind,
        start: Int,
        modifiers: List[String],
        keyword: Int,
        until: Int
    ): (List[Definition], Int) =
      if keyword >= until then (Nil, until)
      else if declaredType(keyword).isDefined then
        val end = terminator(keyword, until)
        (typeDefinitions(owner, start, modifiers, keyword, end), after(end))
      else
        val (stop, name) = declarator(keyword, until, depth = 0, name = -1)
        text(stop) match
          case "(" if name >= keyword =>
            val end = methodEnd(closers(stop) + 1, until)
            val last = if text(end) == "{" then closers(end) else end
            (List(definition(owner, Kind.Method, name, start, last, signature(modifiers, keyword, end))), last + 1)
          case "{" if name == keyword && text(name) == simpleName(owner) =>
            val last = closers(stop)
            (List(definition(owner, Kind.Method, name, start, last, signature(modifiers, keyword, stop))), last + 1)
          case "=" | "," | ";" if name > keyword =>
            // Interface fields are implicitly final.
            val kind = if modifiers.contains("final") || ownerKind == Kind.Trait then Kind.Val else Kind.Var
            val (others, end) = otherFields(stop, until, found = Nil)
            val fields = (name :: others).map: field =>
              val header = s"${joined(keyword, name)} ${joined(field, dimensionsEnd(field + 1))}"
              definition(owner, kind, field, start, end, (modifiers :+ header).mkString(" "))
            (fields, end + 1)
          case _ => (Nil, after(terminator(stop, until)))
        end match
    end member

    /** The names of the fields declared after the first one, and the `;` ending their declaration.
      *
      * @param index
      *   just after the first field's name and dimensions
      */
    @tailrec private def otherFields(index: Int, until: Int, found: List[Int]): (List[Int], Int) =
      if index >= until then (found.reverse, until)
      else
        text(index) match
          case ";"             => (found.reverse, index)
          case "(" | "[" | "{" => otherFields(closers(index) + 1, until, found)
          case "<"             => otherFields(typeArgumentsEnd(index + 1, depth = 1).getOrElse(index + 1), until, found)
          case ","             => otherFields(index + 2, until, (index + 1) :: found)
          case _               => otherFields(index + 1, until, found)

    /** Just after the type arguments opened before `index`, or Absent if their `<` is a comparison. */
    @tailrec private def typeArgumentsEnd(index: Int, depth: Int): Maybe[Int] =
      if depth == 0 then Present(index)
      else
        text(index) match
          case "<"                        => typeArgumentsEnd(index + 1, depth + 1)
          case ">"                        => typeArgumentsEnd(index + 1, depth - 1)
          case "["                        => typeArgumentsEnd(closers(index) + 1, depth)
          case "@"                        => typeArgumentsEnd(annotationEnd(index + 2), depth)
          case "," | "." | "?" | "&"      => typeArgumentsEnd(index + 1, depth)
          case word if isIdentifier(word) => typeArgumentsEnd(index + 1, depth)
          case _                          => Absent

    /** Just after the `[]` pairs from `index`. */
    @tailrec private def dimensionsEnd(index: Int): Int =
      if text(index) == "[" then dimensionsEnd(closers(index) + 1) else index

    /** The first `(`, `=` or `,` outside type arguments, or `;` or `{`, from `index`, and the last name before it.
      *
      * @param name
      *   -1 before any name
      */
    @tailrec private def declarator(index: Int, until: Int, depth: Int, name: Int): (Int, Int) =
      if index >= until then (until, name)
      else
        text(index) match
          case ";" | "{"                                => (index, name)
          case "(" | "=" | "," if depth == 0            => (index, name)
          case "(" | "["                                => declarator(closers(index) + 1, until, depth, name)
          case "<"                                      => declarator(index + 1, until, depth + 1, name)
          case ">"                                      => declarator(index + 1, until, depth - 1, name)
          case "@"                                      => declarator(annotationEnd(index + 2), until, depth, name)
          case word if depth == 0 && isIdentifier(word) => declarator(index + 1, until, depth, index)
          case _                                        => declarator(index + 1, until, depth, name)

    /** The body's `{` or the `;` ending a method's header from `index`, past any annotation element's default. */
    @tailrec private def methodEnd(index: Int, until: Int): Int =
      if index >= until then until
      else
        text(index) match
          case ";" | "{" => index
          case "default" => statementEnd(index, until)
          case "(" | "[" => methodEnd(closers(index) + 1, until)
          case _         => methodEnd(index + 1, until)

    /** The `;` ending the statement at `index`, outside brackets, or `until`. */
    @tailrec private def statementEnd(index: Int, until: Int): Int =
      if index >= until then until
      else
        text(index) match
          case ";"             => index
          case "(" | "[" | "{" => statementEnd(closers(index) + 1, until)
          case _               => statementEnd(index + 1, until)

    /** The declaration's modifiers, without annotations, and the index of its first other token. */
    @tailrec private def modifiers(index: Int, end: Int, kept: List[String]): (List[String], Int) =
      if index >= end then (kept.reverse, index)
      else
        text(index) match
          case "@" if text(index + 1) != "interface" => modifiers(annotationEnd(index + 2), end, kept)
          case "non" if text(index + 1) == "-" && text(index + 2) == "sealed" =>
            modifiers(index + 3, end, "non-sealed" :: kept)
          case modifier if modifierWords(modifier) => modifiers(index + 1, end, modifier :: kept)
          case _                                   => (kept.reverse, index)

    /** @param index
      *   just after the annotation's first name
      */
    @tailrec private def annotationEnd(index: Int): Int = text(index) match
      case "." => annotationEnd(index + 2)
      case "(" => closers(index) + 1
      case _   => index

    /** The `;` or body `{` ending the declaration at `index`, or `until`. */
    @tailrec private def terminator(index: Int, until: Int): Int =
      if index >= until then until
      else
        text(index) match
          case ";" | "{" => index
          case "(" | "[" => terminator(closers(index) + 1, until)
          case _         => terminator(index + 1, until)

    /** Just after the declaration ending at `end`, past its body. */
    private def after(end: Int): Int = if text(end) == "{" then closers(end) + 1 else end + 1

    /** The enum constants from `index`, and just after the `;` ending them, or `until` without one. */
    @tailrec private def constants(
        owner: String,
        index: Int,
        until: Int,
        found: List[Definition]
    ): (List[Definition], Int) =
      if index >= until then (found.reverse, until)
      else
        val (_, name) = modifiers(index, until, kept = Nil)
        text(name) match
          case ";"                        => (found.reverse, name + 1)
          case word if isIdentifier(word) =>
            val arguments = if text(name + 1) == "(" then closers(name + 1) + 1 else name + 1
            val last = if text(arguments) == "{" then closers(arguments) else arguments - 1
            val constant = definition(owner, Kind.EnumCase, name, index, last, joined(name, arguments))
            constants(owner, last + 1, until, constant :: found)
          case _ => constants(owner, name + 1, until, found)

    /** @param first
      *   the declaration's first token, including annotations
      * @param last
      *   its last token, including its body
      */
    private def definition(
        owner: String,
        kind: Kind,
        name: Int,
        first: Int,
        last: Int,
        signature: String
    ): Definition =
      Definition(
        DefinitionName(qualify(owner, text(name))),
        kind,
        location,
        SourceLine(tokens(name).line),
        LineRange(SourceLine(tokens(first).line), SourceLine(tokens(last).line)),
        Signature(signature)
      )

    /** The modifiers, then tokens `from` until `until`. */
    private def signature(modifiers: List[String], from: Int, until: Int): String =
      (modifiers :+ joined(from, until)).mkString(" ")

    /** Tokens `from` until `until`, separated by one space where the source separates them, except after `(` or before
      * `)`.
      */
    private def joined(from: Int, until: Int): String =
      (from until until)
        .map: index =>
          val token = tokens(index)
          val separated = index > from && tokens(index - 1).end < token.start
          if separated && text(index - 1) != "(" && token.text != ")" then s" ${token.text}" else token.text
        .mkString

    /** Empty past the last token. */
    private def text(index: Int): String = if index < tokens.length then tokens(index).text else ""
  end Outliner

  private def isIdentifier(text: String): Boolean =
    text.headOption.exists(head => head.isLetter || head == '_' || head == '$')

  private def qualify(owner: String, name: String): String = if owner.isEmpty then name else s"$owner.$name"

  private def simpleName(qualified: String): String = qualified.substring(qualified.lastIndexOf('.') + 1)
end JavaLanguage
