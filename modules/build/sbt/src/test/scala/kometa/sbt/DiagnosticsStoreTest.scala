package kometa.sbt

import kometa.domain.{ FileDiagnostics, Severity }
import kyo.*
import kyo.test.*

class DiagnosticsStoreTest extends Test[Any]:

  "reset replaces a file's diagnostics, and files not published again keep theirs" in:
    for
      store <- DiagnosticsStore.init
      _ <- store.record(published("core", "A.scala", reset = true, "a1"))
      _ <- store.record(published("core", "B.scala", reset = true, "b1"))
      _ <- store.record(published("core", "A.scala", reset = true))
      stored <- store.snapshot
    yield assert(messagesByFile(stored) == Map("B.scala" -> Chunk("b1")), stored.toString)

  "diagnostics without reset add to the file's diagnostics" in:
    for
      store <- DiagnosticsStore.init
      _ <- store.record(published("core", "A.scala", reset = true, "a1"))
      _ <- store.record(published("core", "A.scala", reset = false, "a2"))
      stored <- store.snapshot
    yield assert(messagesByFile(stored) == Map("A.scala" -> Chunk("a1", "a2")), stored.toString)

  "severity 2, 3 and 4 are Warning, Information and Hint; a missing or unknown one is Error" in:
    def diagnostic(severity: Maybe[Int]): String =
      val severityField = severity.fold("")(code => s""""severity":$code,""")
      s"""{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":1}},$severityField"message":"m"}"""
    val diagnostics =
      Chunk(Present(2), Present(3), Present(4), Absent, Present(5)).map(diagnostic).mkString("[", ",", "]")
    val params =
      s"""{"textDocument":{"uri":"file:/work/A.scala"},"buildTarget":{"uri":"file:/work/#core/Compile"},
         |"reset":true,"diagnostics":$diagnostics}""".stripMargin
    for
      store <- DiagnosticsStore.init
      _ <- store.record(notification(params))
      stored <- store.snapshot
    yield
      val severities = stored.flatMap(_.diagnostics.map(_.severity))
      assert(
        severities == Chunk(Severity.Warning, Severity.Information, Severity.Hint, Severity.Error, Severity.Error),
        severities.toString
      )

  "the same file in two build targets is stored separately" in:
    for
      store <- DiagnosticsStore.init
      _ <- store.record(published("core", "A.scala", reset = true, "core"))
      _ <- store.record(published("coreJS", "A.scala", reset = true, "js"))
      stored <- store.snapshot
    yield assert(
      messagesByTarget(stored) == Map("core" -> Chunk("core"), "coreJS" -> Chunk("js")),
      stored.toString
    )

  "a publish without reset creates a file never seen" in:
    for
      store <- DiagnosticsStore.init
      _ <- store.record(published("core", "A.scala", reset = false, "a1"))
      stored <- store.snapshot
    yield assert(messagesByFile(stored) == Map("A.scala" -> Chunk("a1")), stored.toString)

  "malformed publishDiagnostics params are ignored" in:
    val malformed = notification(
      """{"textDocument":{"uri":"file:/work/A.scala"},"buildTarget":{"uri":"file:/work/#core/Compile"},
        |"reset":true,"diagnostics":[{"message":"no range"}]}""".stripMargin
    )
    for
      store <- DiagnosticsStore.init
      _ <- store.record(published("core", "A.scala", reset = true, "a1"))
      _ <- store.record(malformed)
      stored <- store.snapshot
    yield assert(messagesByFile(stored) == Map("A.scala" -> Chunk("a1")), stored.toString)

  "a diagnostic's color codes are dropped" in:
    // JSON escapes, as sbt sends them.
    val colored = "Could not read definition \\u001b[33mtrait\\u001b[0m \\u001b[35mSuite\\u001b[0m"
    for
      store <- DiagnosticsStore.init
      _ <- store.record(published("core", "A.scala", reset = true, colored))
      stored <- store.snapshot
    yield
      val messages = messagesByFile(stored)
      assert(messages == Map("A.scala" -> Chunk("Could not read definition trait Suite")), messages.toString)

  /** A `build/publishDiagnostics` of one error per message for `file` in `target`. */
  private def published(target: String, file: String, reset: Boolean, messages: String*)(using
      Frame
  ): JsonRpcEnvelope =
    val diagnostics = messages
      .map: message =>
        s"""{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":1}},"severity":1,
           |"message":"$message"}""".stripMargin
      .mkString("[", ",", "]")
    notification(
      s"""{"textDocument":{"uri":"file:/work/$file"},"buildTarget":{"uri":"file:/work/#$target/Compile"},
         |"reset":$reset,"diagnostics":$diagnostics}""".stripMargin
    )

  private def notification(params: String)(using Frame): JsonRpcEnvelope =
    val decoded = Json.decode[Structure.Value](params).getOrThrow
    JsonRpcNotification("build/publishDiagnostics", Present(decoded), extras = Absent)

  private def messagesByTarget(stored: Chunk[FileDiagnostics]): Map[String, Chunk[String]] =
    stored
      .map: file =>
        file.target.stripPrefix("file:/work/#").stripSuffix("/Compile") -> file.diagnostics.map(_.message)
      .toMap

  private def messagesByFile(stored: Chunk[FileDiagnostics]): Map[String, Chunk[String]] =
    stored.map(file => file.fileUri.value.split('/').last -> file.diagnostics.map(_.message)).toMap
end DiagnosticsStoreTest
