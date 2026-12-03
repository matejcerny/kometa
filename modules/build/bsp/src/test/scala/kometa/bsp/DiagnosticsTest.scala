package kometa.bsp

import kometa.CompileStatus
import kometa.Diagnostic
import kometa.FileDiagnostics
import kometa.Position
import kometa.Severity
import kometa.bsp.FakeBspServer.publishDiagnostics
import kyo.*
import kyo.test.*

class DiagnosticsTest extends Test[Any]:
  private val core = Chunk(BuildTargetId("file:/work/#core/Compile"))

  // A successful compile would drop the published errors.
  private val failing = Map("buildTarget/compile" -> """{"statusCode":2}""")

  // Thousands of files, repeated: a narrower test passes even when the race is there.
  "compile returns only after diagnostics sent before its reply are stored".times(20) in:
    val fileCount = 2000
    for
      (client, _) <- FakeBspServer.connect(
        replies = failing,
        beforeCompileReply = _ =>
          Chunk
            .from(1 to fileCount)
            .map(index => publishDiagnostics(s"F$index.scala", reset = true, "Not found: foo"))
      )
      status <- client.compile(core).map(_.status)
      stored <- client.diagnostics
    yield
      assert(status == CompileStatus.Error)
      assert(stored.size == fileCount, s"stored ${stored.size}")
      assert(
        stored.head.diagnostics == Chunk(Diagnostic(Position(1, 2), Position(1, 5), Severity.Error, "Not found: foo"))
      )
    end for

  "reset replaces a file's diagnostics, and files not recompiled keep theirs" in:
    for
      (client, _) <- FakeBspServer.connect(
        replies = failing,
        beforeCompileReply = originIds =>
          if originIds.size == 1 then
            Chunk(
              publishDiagnostics("A.scala", reset = true, "a1"),
              publishDiagnostics("B.scala", reset = true, "b1")
            )
          else Chunk(publishDiagnostics("A.scala", reset = true))
      )
      _ <- client.compile(core)
      _ <- client.compile(core)
      stored <- client.diagnostics
    yield assert(messagesByFile(stored) == Map("B.scala" -> Chunk("b1")))

  "a successful compile drops the stored errors of the targets it compiled only" in:
    val other = Chunk(BuildTargetId("file:/work/#other/Compile"))
    for
      (client, _) <- FakeBspServer.connect(beforeCompileReply =
        originIds =>
          if originIds.size == 1 then Chunk(publishDiagnostics("A.scala", reset = true, "a1")) else Chunk.empty
      )
      _ <- client.compile(other)
      kept <- client.diagnostics
      _ <- client.compile(core)
      cleared <- client.diagnostics
    yield assert(messagesByFile(kept) == Map("A.scala" -> Chunk("a1")) && cleared.isEmpty, s"$kept\n$cleared")

  "a successful compile's reply clears errors in wire order, keeping those published after it" in:
    val request = JsonRpcRequest(
      JsonRpcId(1),
      "buildTarget/compile",
      Present(FakeBspServer.json("""{"targets":[{"uri":"file:/work/#core/Compile"}],"originId":"kometa-1"}""")),
      extras = Absent
    )
    for
      store <- DiagnosticsStore.init
      _ <- store.record(published("core", "A.scala", reset = true, "stale"))
      _ <- store.sent(request)
      _ <- store.record(JsonRpcResponse.success(JsonRpcId(1), FakeBspServer.json("""{"statusCode":1}""")))
      _ <- store.record(published("core", "B.scala", reset = true, "next compile"))
      stored <- store.snapshot
    yield assert(messagesByFile(stored) == Map("B.scala" -> Chunk("next compile")), stored.toString)

  "clearErrors keeps the targets' warnings and other targets' errors" in:
    for
      store <- DiagnosticsStore.init
      _ <- store.record(published("core", "A.scala", reset = true, "error"))
      _ <- store.record(published("core", "A.scala", reset = false, severity = 2, "unused"))
      _ <- store.record(published("coreJS", "A.scala", reset = true, "js"))
      _ <- store.clearErrors(core)
      stored <- store.snapshot
    yield assert(
      messagesByTarget(stored) == Map("core" -> Chunk("unused"), "coreJS" -> Chunk("js")),
      stored.toString
    )

  "diagnostics without reset add to the file's diagnostics" in:
    for
      (client, _) <- FakeBspServer.connect(
        replies = failing,
        beforeCompileReply = _ =>
          Chunk(
            publishDiagnostics("A.scala", reset = true, "a1"),
            publishDiagnostics("A.scala", reset = false, "a2")
          )
      )
      _ <- client.compile(core)
      stored <- client.diagnostics
    yield assert(messagesByFile(stored) == Map("A.scala" -> Chunk("a1", "a2")))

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
      _ <- store.record(
        JsonRpcNotification("build/publishDiagnostics", Present(FakeBspServer.json(params)), extras = Absent)
      )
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
    val malformed = JsonRpcNotification(
      "build/publishDiagnostics",
      Present(
        FakeBspServer.json(
          """{"textDocument":{"uri":"file:/work/A.scala"},"buildTarget":{"uri":"file:/work/#core/Compile"},
          |"reset":true,"diagnostics":[{"message":"no range"}]}""".stripMargin
        )
      ),
      extras = Absent
    )
    for
      store <- DiagnosticsStore.init
      _ <- store.record(published("core", "A.scala", reset = true, "a1"))
      _ <- store.record(malformed)
      stored <- store.snapshot
    yield assert(messagesByFile(stored) == Map("A.scala" -> Chunk("a1")), stored.toString)

  private def published(target: String, file: String, reset: Boolean, messages: String*)(using
      Frame
  ): JsonRpcEnvelope =
    published(target, file, reset, severity = 1, messages*)

  private def published(target: String, file: String, reset: Boolean, severity: Int, messages: String*)(using
      Frame
  ): JsonRpcEnvelope =
    val diagnostics = messages
      .map: message =>
        s"""{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":1}},"severity":$severity,
           |"message":"$message"}""".stripMargin
      .mkString("[", ",", "]")
    val params =
      s"""{"textDocument":{"uri":"file:/work/$file"},"buildTarget":{"uri":"file:/work/#$target/Compile"},
         |"reset":$reset,"diagnostics":$diagnostics}""".stripMargin
    JsonRpcNotification("build/publishDiagnostics", Present(FakeBspServer.json(params)), extras = Absent)

  private def messagesByTarget(stored: Chunk[FileDiagnostics]): Map[String, Chunk[String]] =
    stored
      .map: file =>
        file.target.stripPrefix("file:/work/#").stripSuffix("/Compile") -> file.diagnostics.map(_.message)
      .toMap

  "a diagnostic's color codes are dropped" in:
    // JSON escapes, as sbt sends them.
    val colored = "Could not read definition \\u001b[33mtrait\\u001b[0m \\u001b[35mSuite\\u001b[0m"
    for
      (client, _) <- FakeBspServer.connect(
        replies = failing,
        beforeCompileReply = _ => Chunk(publishDiagnostics("A.scala", reset = true, colored))
      )
      _ <- client.compile(core)
      stored <- client.diagnostics
    yield
      val messages = messagesByFile(stored)
      assert(messages == Map("A.scala" -> Chunk("Could not read definition trait Suite")), messages.toString)

  private def messagesByFile(stored: Chunk[FileDiagnostics]): Map[String, Chunk[String]] =
    stored.map(file => file.fileUri.split('/').last -> file.diagnostics.map(_.message)).toMap
end DiagnosticsTest
