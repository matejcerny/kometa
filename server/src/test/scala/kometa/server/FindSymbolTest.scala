package kometa.server

import kometa.Definition
import kometa.FailedFile
import kometa.GitFailed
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
  private val catsEffect = indexed("cats-effect", IndexSnapshot(Chunk(flatMap, io), failedFiles = Chunk.empty))

  "each hit is a line with kind, name and absolute location, then the signature" in:
    val outcome = FindSymbol.reply(Chunk(catsEffect), FindSymbol.Input("flatMap"))
    val expected =
      """method  cats.effect.IO.flatMap  /repos/cats-effect/core/src/main/scala/cats/effect/IO.scala:120
        |        def flatMap[B](f: A => IO[B]): IO[B]""".stripMargin
    assert(!outcome.isError && text(outcome) == expected, outcome.toString)

  "kinds filter the hits, ignoring case" in:
    val outcome = FindSymbol.reply(Chunk(catsEffect), FindSymbol.Input("io", kinds = Chunk("CLASS")))
    assert(text(outcome).startsWith("class  cats.effect.IO  ") && !text(outcome).contains("flatMap"), text(outcome))

  "an unknown kind is an error listing the known ones" in:
    val outcome = FindSymbol.reply(Chunk(catsEffect), FindSymbol.Input("io", kinds = Chunk("function")))
    assert(outcome.isError && text(outcome).contains("function") && text(outcome).contains("method"), text(outcome))

  "no hits says so" in:
    val outcome = FindSymbol.reply(Chunk(catsEffect), FindSymbol.Input("missing"))
    assert(!outcome.isError && text(outcome) == """No symbols match "missing".""", text(outcome))

  "files that failed to parse are named by absolute path" in:
    val failed = FailedFile(Path("src/Broken.scala"), ParseError("3:5: expected ="))
    val snapshot = IndexSnapshot(Chunk(flatMap), failedFiles = Chunk(failed))
    val outcome = FindSymbol.reply(Chunk(indexed("cats-effect", snapshot)), FindSymbol.Input("flatMap"))
    val lastLine = text(outcome).linesIterator.toList.last
    assert(lastLine == "  /repos/cats-effect/src/Broken.scala: 3:5: expected =", text(outcome))

  "ranks and limits hits across workspaces" in:
    val ioApp = flatMap.copy(name = "cats.effect.IOApp", kind = Kind.Trait)
    val kyo = indexed("kyo", IndexSnapshot(Chunk(ioApp, io.copy(name = "kyo.IO")), failedFiles = Chunk.empty))
    val outcome = FindSymbol.reply(
      Chunk(indexed("cats-effect", IndexSnapshot(Chunk(ioApp), failedFiles = Chunk.empty)), kyo),
      FindSymbol.Input("io", limit = 2)
    )
    val hits = text(outcome).linesIterator.filterNot(_.startsWith(" ")).map(_.split("  ").drop(1).mkString("  "))
    val expected = List(
      "kyo.IO  /repos/kyo/core/src/main/scala/cats/effect/IO.scala:10",
      "cats.effect.IOApp  /repos/cats-effect/core/src/main/scala/cats/effect/IO.scala:120"
    )
    assert(hits.toList == expected, text(outcome))

  "a file seen from a workspace and its subfolder's workspace counts once" in:
    val failed = FailedFile(Path("core/src/Broken.scala"), ParseError("3:5: expected ="))
    val repository = indexed("cats-effect", IndexSnapshot(Chunk(flatMap, io), failedFiles = Chunk(failed)))
    val core = FindSymbol.Indexed(
      "core",
      Path("/repos/cats-effect/core"),
      Right(
        IndexSnapshot(
          Chunk(flatMap.copy(path = Path("src/main/scala/cats/effect/IO.scala"))),
          failedFiles = Chunk(failed.copy(path = Path("src/Broken.scala")))
        )
      )
    )
    val outcome = FindSymbol.reply(Chunk(repository, core), FindSymbol.Input("io"))
    val lines = text(outcome).linesIterator.toList
    val expected = List(
      "class  cats.effect.IO  /repos/cats-effect/core/src/main/scala/cats/effect/IO.scala:10",
      "        sealed abstract class IO[+A]",
      "method  cats.effect.IO.flatMap  /repos/cats-effect/core/src/main/scala/cats/effect/IO.scala:120",
      "        def flatMap[B](f: A => IO[B]): IO[B]",
      "Failed to parse, searched by their last good symbols:",
      "  /repos/cats-effect/core/src/Broken.scala: 3:5: expected ="
    )
    assert(lines == expected, text(outcome))

  "a workspace whose files could not be listed is skipped and named" in:
    val metals = FindSymbol.Indexed("metals", Path("/repos/metals"), Left(GitFailed("git ls-files failed: boom")))
    val outcome = FindSymbol.reply(Chunk(catsEffect, metals), FindSymbol.Input("flatMap"))
    val lines = text(outcome).linesIterator.toList
    assert(
      !outcome.isError && lines.head.startsWith(
        "method  "
      ) && lines.last == "Skipped metals: git ls-files failed: boom",
      text(outcome)
    )

  "every workspace skipped is an error" in:
    val metals = FindSymbol.Indexed("metals", Path("/repos/metals"), Left(GitFailed("git ls-files failed: boom")))
    val outcome = FindSymbol.reply(Chunk(metals), FindSymbol.Input("flatMap"))
    assert(outcome.isError && text(outcome) == "Skipped metals: git ls-files failed: boom", text(outcome))

  private def indexed(name: String, snapshot: IndexSnapshot): FindSymbol.Indexed =
    FindSymbol.Indexed(name, Path("/repos", name), Right(snapshot))

  private def text(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString
end FindSymbolTest
