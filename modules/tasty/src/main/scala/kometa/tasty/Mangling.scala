package kometa.tasty

import kyo.*
import scala.util.matching.Regex

/** Names as the compiler writes them in class files and Scala 2 signatures, e.g. `$colon$colon` for `::`. */
private[tasty] object Mangling:
  private val operators: Map[Char, String] = Map(
    '~' -> "tilde",
    '=' -> "eq",
    '<' -> "less",
    '>' -> "greater",
    '!' -> "bang",
    '#' -> "hash",
    '%' -> "percent",
    '^' -> "up",
    '&' -> "amp",
    '|' -> "bar",
    '*' -> "times",
    '/' -> "div",
    '+' -> "plus",
    '-' -> "minus",
    ':' -> "colon",
    '\\' -> "bslash",
    '?' -> "qmark",
    '@' -> "at"
  )

  private val operatorsByCode = operators.map(_.swap)

  /** `$` and an operator's code, or `$u` and a UTF-16 code unit in hex, as Scala's `NameTransformer.decode` reads them.
    */
  private val mangled = Regex(s"""\\$$(?:(${operators.values.mkString("|")})|u([0-9A-F][0-9A-Fa-f]{3}))""")

  def encode(name: String): String =
    name.flatMap: char =>
      operators.get(char) match
        case Some(operator)                               => "$" + operator
        case None if Character.isJavaIdentifierPart(char) => char.toString
        case None                                         => f"$$u${char.toInt}%04X"

  def decode(name: String): String =
    mangled.replaceAllIn(
      name,
      found =>
        val char = Maybe(found.group(1)).fold(Integer.parseInt(found.group(2), 16).toChar)(operatorsByCode)
        Regex.quoteReplacement(char.toString)
    )
end Mangling
