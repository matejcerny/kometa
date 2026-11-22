package kometa.bsp

import kometa.bsp.CompileProgress.*
import kyo.*
import kyo.test.*

class CompileProgressTest extends Test[Any]:
  private val core = Chunk(BuildTargetId("file:/work/#core/Compile"))

  // Shaped like sbt's: no `originId`, the target in `data`.
  private def task(method: String, taskId: String, fields: String) =
    s"build/$method" -> s"""{"taskId":{"id":"$taskId","parents":[]},"eventTime":1,$fields}"""
  private def data(dataKind: String, target: String) =
    s""""dataKind":"$dataKind","data":{"target":{"uri":"file:/work/#$target/Compile"}}"""

  "compile reports the progress of its own targets' tasks only" in {
    for
      (client, _) <- FakeBspServer.connect(beforeCompileReply =
        _ =>
          Chunk(
            task("taskStart", "7", s""""message":"Compiling core",${data("compile-task", "core")}"""),
            task("taskStart", "8", s""""message":"Compiling other",${data("compile-task", "other")}"""),
            task(
              "taskProgress",
              "7",
              s""""message":"Compiling core (50%)","total":100,"progress":50,${data("compile-progress", "core")}"""
            ),
            task("taskFinish", "8", """"message":"Compiled other","status":1"""),
            task("taskFinish", "7", """"message":"Compiled core","status":1""")
          )
      )
      events <- AtomicRef.init(Chunk.empty[CompileProgress])
      _ <- client.compile(core, onProgress = event => events.updateAndGet(_.append(event)).unit)
      reported <- events.get
    yield assert(
      reported == Chunk(
        Started("7", Present("Compiling core")),
        Progressed("7", Present("Compiling core (50%)"), progress = Present(50L), total = Present(100L)),
        Finished("7", Present("Compiled core"))
      ),
      reported.toString
    )
    end for
  }

  "a compile's reply hands its target's next tasks to the following compile" in {
    for
      listeners <- ProgressListeners.init
      first <- AtomicRef.init(Chunk.empty[CompileProgress])
      second <- AtomicRef.init(Chunk.empty[CompileProgress])
      // Nested, so the first compile's cleanup hasn't run when its reply arrives.
      _ <- listeners.listen("kometa-1", core, event => first.updateAndGet(_.append(event)).unit)(
        listeners.listen("kometa-2", core, event => second.updateAndGet(_.append(event)).unit)(
          listeners
            .sent(compileRequest(1, "kometa-1"))
            .andThen(listeners.sent(compileRequest(2, "kometa-2")))
            .andThen(
              listeners.deliver(JsonRpcResponse.success(JsonRpcId(1), FakeBspServer.json("""{"statusCode":1}""")))
            )
            .andThen(
              listeners.deliver(
                notification(task("taskStart", "8", s""""message":"Compiling core",${data("compile-task", "core")}"""))
              )
            )
        )
      )
      firstReported <- first.get
      secondReported <- second.get
    yield assert(
      firstReported.isEmpty && secondReported == Chunk(Started("8", Present("Compiling core"))),
      s"first: $firstReported, second: $secondReported"
    )
    end for
  }

  "a listener gets no events after its compile returns" in {
    for
      listeners <- ProgressListeners.init
      events <- AtomicRef.init(Chunk.empty[CompileProgress])
      _ <- listeners.listen("kometa-1", core, event => events.updateAndGet(_.append(event)).unit)(
        listeners
          .sent(compileRequest(1, "kometa-1"))
          .andThen(listeners.deliver(notification(task("taskStart", "7", data("compile-task", "core")))))
      )
      _ <- listeners.deliver(notification(task("taskProgress", "7", """"progress":1,"total":2""")))
      _ <- listeners.deliver(notification(task("taskFinish", "7", """"status":1""")))
      _ <- listeners.deliver(notification(task("taskStart", "8", data("compile-task", "core"))))
      reported <- events.get
    yield assert(reported == Chunk(Started("7", message = Absent)), reported.toString)
  }

  "a listener is removed when its compile aborts" in {
    for
      listeners <- ProgressListeners.init
      events <- AtomicRef.init(Chunk.empty[CompileProgress])
      _ <- Abort.run[String](
        listeners.listen("kometa-1", core, event => events.updateAndGet(_.append(event)).unit)(
          listeners.sent(compileRequest(1, "kometa-1")).andThen(Abort.fail("sbt died"))
        )
      )
      _ <- listeners.deliver(notification(task("taskStart", "7", data("compile-task", "core"))))
      reported <- events.get
    yield assert(reported.isEmpty, reported.toString)
  }

  private def compileRequest(requestId: Long, originId: String)(using Frame): JsonRpcRequest =
    JsonRpcRequest(
      JsonRpcId(requestId),
      "buildTarget/compile",
      Present(FakeBspServer.json(s"""{"targets":[{"uri":"file:/work/#core/Compile"}],"originId":"$originId"}""")),
      extras = Absent
    )

  private def notification(methodAndParams: (String, String))(using Frame): JsonRpcNotification =
    val (method, params) = methodAndParams
    JsonRpcNotification(method, Present(FakeBspServer.json(params)), extras = Absent)
end CompileProgressTest
