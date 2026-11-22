package kometa.bsp

import kometa.bsp.FakeBspServer.publishDiagnostics
import kyo.*
import kyo.test.*

class DiagnosticsTest extends Test[Any]:
  private val core = Chunk(BuildTargetId("file:/work/#core/Compile"))

  // Thousands of files, repeated: a narrower test passes even when the race is there.
  "compile returns only after diagnostics sent before its reply are stored".times(20) in {
    val fileCount = 2000
    for
      (client, _) <- FakeBspServer.connect(
        replies = Map("buildTarget/compile" -> """{"statusCode":2}"""),
        beforeCompileReply = originIds =>
          Chunk
            .from(1 to fileCount)
            .map(index => publishDiagnostics(s"F$index.scala", originIds.last, reset = true, "Not found: foo"))
      )
      status <- client.compile(core)
      stored <- client.diagnostics
    yield
      assert(status == CompileStatus.Error)
      assert(stored.size == fileCount, s"stored ${stored.size}")
      assert(
        stored.head.diagnostics == Chunk(Diagnostic(Position(1, 2), Position(1, 5), Severity.Error, "Not found: foo"))
      )
    end for
  }

  "reset replaces a file's diagnostics, and files not recompiled keep theirs" in {
    for
      (client, _) <- FakeBspServer.connect(beforeCompileReply =
        originIds =>
          if originIds.size == 1 then
            Chunk(
              publishDiagnostics("A.scala", originIds.last, reset = true, "a1"),
              publishDiagnostics("B.scala", originIds.last, reset = true, "b1")
            )
          else Chunk(publishDiagnostics("A.scala", originIds.last, reset = true))
      )
      _ <- client.compile(core)
      _ <- client.compile(core)
      stored <- client.diagnostics
    yield assert(messagesByFile(stored) == Map("B.scala" -> Chunk("b1")))
  }

  "diagnostics without reset add to the file's diagnostics" in {
    for
      (client, _) <- FakeBspServer.connect(beforeCompileReply =
        originIds =>
          Chunk(
            publishDiagnostics("A.scala", originIds.last, reset = true, "a1"),
            publishDiagnostics("A.scala", originIds.last, reset = false, "a2")
          )
      )
      _ <- client.compile(core)
      stored <- client.diagnostics
    yield assert(messagesByFile(stored) == Map("A.scala" -> Chunk("a1", "a2")))
  }

  "late diagnostics from an overlapped compile are dropped" in {
    for
      (client, _) <- FakeBspServer.connect(beforeCompileReply =
        originIds =>
          if originIds.size == 1 then Chunk(publishDiagnostics("A.scala", originIds.last, reset = true, "a1"))
          else
            Chunk(
              publishDiagnostics("A.scala", originIds.last, reset = true),
              publishDiagnostics("A.scala", originIds.head, reset = false, "stale")
            )
      )
      _ <- client.compile(core)
      _ <- client.compile(core)
      stored <- client.diagnostics
    yield assert(messagesByFile(stored) == Map.empty)
  }

  "severity 2, 3 and 4 are Warning, Information and Hint; a missing or unknown one is Error" in {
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
    end for
  }

  private def messagesByFile(stored: Chunk[FileDiagnostics]): Map[String, Chunk[String]] =
    stored.map(file => file.fileUri.split('/').last -> file.diagnostics.map(_.message)).toMap
end DiagnosticsTest
