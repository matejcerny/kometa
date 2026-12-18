package kometa.server

import kometa.domain.{ BuildFailure, FormatStatus, Formatted }
import kometa.server.domain.{ FormatInput, FormatTarget, FormattedFiles, WorkspaceName }
import kyo.*
import kyo.McpHandler.ToolOutcome
import kyo.test.*

class FormatTest extends Test[Any]:
  "scope files takes paths and no workspace" in:
    val targets = Chunk(
      FormatInput(scope = "files", paths = Chunk("A.scala", "B.scala")),
      FormatInput(scope = "files"),
      FormatInput(scope = "files", paths = Chunk("A.scala"), workspace = Present("kometa"))
    ).map(Format.target)
    val expected = Chunk(
      Right(FormatTarget.Files(Chunk("A.scala", "B.scala"))),
      Left("Scope files needs paths."),
      Left("Scope files takes no workspace.")
    )
    assert(targets == expected, targets.toString)

  "scope all takes an optional workspace and no paths" in:
    val targets = Chunk(
      FormatInput(scope = "all", workspace = Present("kometa")),
      FormatInput(scope = "all"),
      FormatInput(scope = "all", paths = Chunk("A.scala"), workspace = Present("kometa"))
    ).map(Format.target)
    val expected = Chunk(
      Right(FormatTarget.All(Present("kometa"))),
      Right(FormatTarget.All(workspace = Absent)),
      Left("Scope all takes no paths.")
    )
    assert(targets == expected, targets.toString)

  "an unknown scope lists the known ones" in:
    val target = Format.target(FormatInput(scope = "module"))
    assert(target == Left("Unknown scope: module. Known: files, all."), target.toString)

  "lists the files that changed in every workspace" in:
    val outcome = Format.filesReply(
      Chunk(
        FormattedFiles(WorkspaceName("first"), Right(finished), Chunk(Path("/first/A.scala"))),
        FormattedFiles(WorkspaceName("second"), Right(finished), Chunk(Path("/second/B.scala")))
      )
    )
    val expected =
      """Changed 2 files; re-read before editing:
        |/first/A.scala
        |/second/B.scala""".stripMargin
    assert(!outcome.isError && textOf(outcome) == expected, textOf(outcome))

  "says when no file changed" in:
    val outcome = Format.filesReply(Chunk(FormattedFiles(WorkspaceName("first"), Right(finished), Chunk.empty)))
    assert(!outcome.isError && textOf(outcome) == "Already formatted.", textOf(outcome))

  "a failed format shows sbt's message and logged errors after the files that changed anyway" in:
    val failed = Formatted(FormatStatus.Failed("(lib / scalafmtOnly) boom"), Chunk("B.scala: illegal start"))
    val outcome =
      Format.filesReply(Chunk(FormattedFiles(WorkspaceName("first"), Right(failed), Chunk(Path("/first/A.scala")))))
    val expected =
      """Changed 1 file; re-read before editing:
        |/first/A.scala
        |Formatting failed in first: (lib / scalafmtOnly) boom
        |error: B.scala: illegal start""".stripMargin
    assert(!outcome.isError && textOf(outcome) == expected, textOf(outcome))

  "a build without sbt-scalafmt gets the line to add" in:
    val missing = Formatted(FormatStatus.PluginMissing, Chunk.empty)
    val outcome = Format.filesReply(Chunk(FormattedFiles(WorkspaceName("first"), Right(missing), Chunk.empty)))
    val expected =
      """first lacks sbt-scalafmt: add addSbtPlugin("org.scalameta" % "sbt-scalafmt" % ...) to project/plugins.sbt."""
    assert(!outcome.isError && textOf(outcome) == expected, textOf(outcome))

  "is an error only when no workspace's sbt formatted" in:
    val unreachable = FormattedFiles(WorkspaceName("first"), Left(BuildFailure("sbt is gone")), Chunk.empty)
    val formatted = FormattedFiles(WorkspaceName("second"), Right(finished), Chunk.empty)
    val alone = Format.filesReply(Chunk(unreachable))
    val mixed = Format.filesReply(Chunk(unreachable, formatted))
    assert(
      alone.isError && textOf(alone) == "Could not format in first: sbt is gone" && !mixed.isError,
      s"${textOf(alone)}\n${textOf(mixed)}"
    )

  private val finished = Formatted(FormatStatus.Finished, Chunk.empty)

  private def textOf(outcome: ToolOutcome): String =
    outcome.content.collect { case McpContent.Text(text, _) => text }.mkString
end FormatTest
