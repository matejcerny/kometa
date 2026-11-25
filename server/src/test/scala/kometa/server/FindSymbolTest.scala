package kometa.server

import kometa.Definition
import kometa.FailedFile
import kometa.IndexSnapshot
import kometa.Kind
import kometa.ParseError
import kyo.*
import kyo.McpHandler.ToolOutcome
import kyo.test.*

class FindSymbolTest extends Test[Any]:
  private val flatMap = Definition(
    name = "cats.effect.IO.flatMap",
    kind = Kind.Method,
    path = Path("core/src/main/scala/cats/effect/IO.scala"),
    line = 120,
    signature = "def flatMap[B](f: A => IO[B]): IO[B]"
  )
  private val io = Definition(
    name = "cats.effect.IO",
    kind = Kind.Class,
    path = Path("core/src/main/scala/cats/effect/IO.scala"),
    line = 10,
    signature = "sealed abstract class IO[+A]"
  )
  private val snapshot = IndexSnapshot(Chunk(flatMap, io), failedFiles = Chunk.empty)

  "each hit is a line with kind, name and location, then the signature" in:
    val outcome = FindSymbol.reply(snapshot, FindSymbol.Input("flatMap"))
    val expected =
      """method  cats.effect.IO.flatMap  core/src/main/scala/cats/effect/IO.scala:120
        |        def flatMap[B](f: A => IO[B]): IO[B]""".stripMargin
    assert(!outcome.isError && text(outcome) == expected, outcome.toString)

  "kinds filter the hits, ignoring case" in:
    val outcome = FindSymbol.reply(snapshot, FindSymbol.Input("io", kinds = Chunk("CLASS")))
    assert(text(outcome).startsWith("class  cats.effect.IO  ") && !text(outcome).contains("flatMap"), text(outcome))

  "an unknown kind is an error listing the known ones" in:
    val outcome = FindSymbol.reply(snapshot, FindSymbol.Input("io", kinds = Chunk("function")))
    assert(outcome.isError && text(outcome).contains("function") && text(outcome).contains("method"), text(outcome))

  "no hits says so" in:
    val outcome = FindSymbol.reply(snapshot, FindSymbol.Input("missing"))
    assert(!outcome.isError && text(outcome) == """No symbols match "missing".""", text(outcome))

  "files that failed to parse are named" in:
    val failed = FailedFile(Path("src/Broken.scala"), ParseError("3:5: expected ="))
    val outcome = FindSymbol.reply(snapshot.copy(failedFiles = Chunk(failed)), FindSymbol.Input("flatMap"))
    assert(text(outcome).linesIterator.toList.last == "  src/Broken.scala: 3:5: expected =", text(outcome))

  private def text(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString
end FindSymbolTest
