package kometa.bsp

import kometa.LogLevel
import kometa.LogLine
import kometa.bsp.CompileProgress.*
import kyo.*
import kyo.test.*

class CompileProgressTest extends Test[Any]:
  private val core = Chunk(BuildTargetId("file:/work/#core/Compile"))
  private val other = Chunk(BuildTargetId("file:/work/#other/Compile"))

  // Shaped like sbt's: no `originId`, the target in `data`.
  private def task(method: String, taskId: String, fields: String): (String, String) =
    s"build/$method" -> s"""{"taskId":{"id":"$taskId","parents":[]},"eventTime":1,$fields}"""
  private def data(dataKind: String, target: String): String =
    s""""dataKind":"$dataKind","data":{"target":{"uri":"file:/work/#$target/Compile"}}"""

  "compile reports the progress of its own targets' tasks only" in:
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

  "a compile's reply hands its target's next tasks to the following compile" in:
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

  "a logged error goes to the first compile sent and not yet answered" in:
    def logged(message: String): JsonRpcNotification =
      notification("build/logMessage" -> s"""{"type":1,"message":"$message"}""")
    for
      listeners <- ProgressListeners.init
      // Nested, so no compile's cleanup runs before the last log.
      ((((), third), second), first) <- listeners.listen("kometa-1", core, _ => ())(
        listeners.listen("kometa-2", core, _ => ())(
          listeners.listen("kometa-3", core, _ => ())(
            listeners
              .sent(compileRequest(2, "kometa-2"))
              .andThen(listeners.sent(compileRequest(3, "kometa-3")))
              .andThen(listeners.deliver(logged("before the second's reply")))
              .andThen(
                listeners.deliver(JsonRpcResponse.success(JsonRpcId(2), FakeBspServer.json("""{"statusCode":2}""")))
              )
              .andThen(listeners.deliver(logged("after the second's reply")))
          )
        )
      )
    yield assert(
      first.isEmpty && second == Chunk("before the second's reply") && third == Chunk("after the second's reply"),
      s"first: $first, second: $second, third: $third"
    )
    end for

  "logs and tasks go to the first request sent, not the first registered" in:
    for
      listeners <- ProgressListeners.init
      first <- AtomicRef.init(Chunk.empty[CompileProgress])
      second <- AtomicRef.init(Chunk.empty[CompileProgress])
      // Nested, so neither cleanup runs before the last event.
      (((), secondErrors), firstErrors) <- listeners.listen(
        "kometa-1",
        core,
        event => first.updateAndGet(_.append(event)).unit
      )(
        listeners.listen("kometa-2", core, event => second.updateAndGet(_.append(event)).unit)(
          listeners
            .sent(compileRequest(2, "kometa-2"))
            .andThen(listeners.sent(compileRequest(1, "kometa-1")))
            .andThen(deliverAll(listeners)(task("taskStart", "7", data("compile-task", "core"))))
            .andThen(listeners.deliver(notification("build/logMessage" -> """{"type":1,"message":"boom"}""")))
        )
      )
      firstReported <- first.get
      secondReported <- second.get
    yield assert(
      firstReported.isEmpty && firstErrors.isEmpty &&
        secondReported == Chunk(Started("7", message = Absent)) && secondErrors == Chunk("boom"),
      s"first: $firstReported, $firstErrors; second: $secondReported, $secondErrors"
    )
    end for

  "a log goes to the first compile or test sent and unanswered, a compile keeping one-line errors, a test every line" in:
    def logged(messageType: Int, message: String): JsonRpcNotification =
      notification("build/logMessage" -> s"""{"type":$messageType,"message":"$message"}""")
    val testRequest = request(
      2,
      "buildTarget/test",
      """{"targets":[{"uri":"file:/work/#core/Test"}],"originId":"kometa-2","dataKind":"scala-test",
        |"data":{"testClasses":[{"target":{"uri":"file:/work/#core/Test"},"classes":["*"]}]}}""".stripMargin
    )
    for
      listeners <- ProgressListeners.init
      // Nested, so neither cleanup runs before the last log.
      (((), tested), compiled) <- listeners.listen("kometa-1", core, _ => ())(
        listeners.listenTest("kometa-2", _ => ())(
          listeners
            .sent(compileRequest(1, "kometa-1"))
            .andThen(listeners.sent(testRequest))
            .andThen(listeners.deliver(logged(messageType = 1, "boom")))
            .andThen(listeners.deliver(logged(messageType = 1, "bang\\n  at A.scala:1")))
            .andThen(listeners.deliver(logged(messageType = 3, "compiling")))
            .andThen(
              listeners.deliver(JsonRpcResponse.success(JsonRpcId(1), FakeBspServer.json("""{"statusCode":1}""")))
            )
            .andThen(listeners.deliver(logged(messageType = 1, "failed\\n  at ATest.scala:7")))
            .andThen(listeners.deliver(logged(messageType = 3, "passed")))
        )
      )
    yield assert(
      compiled == Chunk("boom") &&
        tested == Chunk(LogLine(LogLevel.Error, "failed\n  at ATest.scala:7"), LogLine(LogLevel.Info, "passed")),
      s"compiled: $compiled, tested: $tested"
    )
    end for

  "a listener gets no events after its compile returns" in:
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

  "a listener is removed when its compile aborts" in:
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

  "a taskStart without decodable compile-task data routes nowhere, nor do its later events" in:
    for events <- reported(core)(listeners =>
        deliverAll(listeners)(
          task("taskStart", "7", data("compile-progress", "core")),
          task("taskStart", "8", """"dataKind":"compile-task""""),
          task("taskStart", "9", """"message":"Compiling core""""),
          task("taskStart", "10", """"dataKind":"compile-task","data":{"target":"core"}"""),
          task("taskProgress", "7", """"progress":1,"total":2"""),
          task("taskProgress", "8", """"progress":1,"total":2"""),
          task("taskFinish", "9", """"status":1"""),
          task("taskFinish", "10", """"status":1""")
        )
      )
    yield assert(events.isEmpty, events.toString)

  "progress or finish for an unknown task ID is dropped" in:
    for events <- reported(core)(listeners =>
        deliverAll(listeners)(
          task("taskStart", "7", data("compile-task", "core")),
          task("taskProgress", "9", """"progress":1,"total":2"""),
          task("taskFinish", "9", """"status":1""")
        )
      )
    yield assert(events == Chunk(Started("7", message = Absent)), events.toString)

  "progress after a task's finish is dropped" in:
    for events <- reported(core)(listeners =>
        deliverAll(listeners)(
          task("taskStart", "7", data("compile-task", "core")),
          task("taskFinish", "7", """"status":1"""),
          task("taskProgress", "7", """"progress":1,"total":2""")
        )
      )
    yield assert(events == Chunk(Started("7", message = Absent), Finished("7", message = Absent)), events.toString)

  "overlapping compiles of different targets each get only their own tasks" in:
    for (first, second) <- reportedByTwo(core, other)(listeners =>
        deliverAll(listeners)(
          task("taskStart", "7", data("compile-task", "core")),
          task("taskStart", "8", data("compile-task", "other")),
          task("taskFinish", "8", """"status":1"""),
          task("taskFinish", "7", """"status":1""")
        )
      )
    yield
      assert(first == Chunk(Started("7", message = Absent), Finished("7", message = Absent)), first.toString)
      assert(second == Chunk(Started("8", message = Absent), Finished("8", message = Absent)), second.toString)

  "of two compiles of the same target, the first sent claims the task" in:
    for (first, second) <- reportedByTwo(core, core)(listeners =>
        deliverAll(listeners)(task("taskStart", "7", data("compile-task", "core")))
      )
    yield assert(first == Chunk(Started("7", message = Absent)) && second.isEmpty, s"first: $first, second: $second")

  "a malformed reply with an ID retires its compile like a response" in:
    val malformed = JsonRpcMalformedMessage(
      Present(JsonRpcId(1)),
      reason = "null result",
      raw = FakeBspServer.json("""{"jsonrpc":"2.0","id":1,"result":null}""")
    )
    for (first, second) <- reportedByTwo(core, core)(listeners =>
        listeners
          .deliver(malformed)
          .andThen(deliverAll(listeners)(task("taskStart", "8", data("compile-task", "core"))))
      )
    yield assert(first.isEmpty && second == Chunk(Started("8", message = Absent)), s"first: $first, second: $second")

  "sent ignores other requests and compile requests whose params don't decode" in:
    for events <- reported(core)(listeners =>
        listeners
          .sent(
            request(2, "buildTarget/run", """{"target":{"uri":"file:/work/#core/Compile"},"originId":"kometa-1"}""")
          )
          .andThen(listeners.sent(request(3, "buildTarget/compile", """{"originId":"kometa-1"}""")))
          .andThen(listeners.deliver(JsonRpcResponse.success(JsonRpcId(2), FakeBspServer.json("{}"))))
          .andThen(listeners.deliver(JsonRpcResponse.success(JsonRpcId(3), FakeBspServer.json("{}"))))
          .andThen(deliverAll(listeners)(task("taskStart", "7", data("compile-task", "core"))))
      )
    yield assert(events == Chunk(Started("7", message = Absent)), events.toString)

  "malformed task params are ignored" in:
    for events <- reported(core)(listeners =>
        deliverAll(listeners)(
          "build/taskStart" -> """{"taskId":"8"}""",
          task("taskStart", "7", data("compile-task", "core")),
          task("taskProgress", "7", """"progress":"half""""),
          task("taskFinish", "7", """"status":1""")
        )
      )
    yield assert(events == Chunk(Started("7", message = Absent), Finished("7", message = Absent)), events.toString)

  /** Runs `body` inside a sent compile `kometa-1` (request 1) of `targets` and returns the events it got. */
  private def reported(targets: Chunk[BuildTargetId])(body: ProgressListeners => Unit < Async)(using
      Frame
  ): Chunk[CompileProgress] < Async =
    for
      listeners <- ProgressListeners.init
      events <- AtomicRef.init(Chunk.empty[CompileProgress])
      _ <- listeners.listen("kometa-1", targets, event => events.updateAndGet(_.append(event)).unit)(
        listeners.sent(compileRequest(1, "kometa-1")).andThen(body(listeners))
      )
      reported <- events.get
    yield reported

  /** Runs `body` inside overlapping compiles `kometa-1` and `kometa-2`, sent in that order as requests 1 and 2, and
    * returns the events each got.
    */
  private def reportedByTwo(firstTargets: Chunk[BuildTargetId], secondTargets: Chunk[BuildTargetId])(
      body: ProgressListeners => Unit < Async
  )(using Frame): (Chunk[CompileProgress], Chunk[CompileProgress]) < Async =
    for
      listeners <- ProgressListeners.init
      first <- AtomicRef.init(Chunk.empty[CompileProgress])
      second <- AtomicRef.init(Chunk.empty[CompileProgress])
      _ <- listeners.listen("kometa-1", firstTargets, event => first.updateAndGet(_.append(event)).unit)(
        listeners.listen("kometa-2", secondTargets, event => second.updateAndGet(_.append(event)).unit)(
          listeners
            .sent(compileRequest(1, "kometa-1"))
            .andThen(listeners.sent(compileRequest(2, "kometa-2")))
            .andThen(body(listeners))
        )
      )
      firstReported <- first.get
      secondReported <- second.get
    yield (firstReported, secondReported)

  private def deliverAll(listeners: ProgressListeners)(notifications: (String, String)*)(using Frame): Unit < Async =
    Kyo.foreachDiscard(Chunk.from(notifications))(methodAndParams => listeners.deliver(notification(methodAndParams)))

  private def compileRequest(requestId: Long, originId: String)(using Frame): JsonRpcRequest =
    request(
      requestId,
      "buildTarget/compile",
      s"""{"targets":[{"uri":"file:/work/#core/Compile"}],"originId":"$originId"}"""
    )

  private def request(requestId: Long, method: String, params: String)(using Frame): JsonRpcRequest =
    JsonRpcRequest(JsonRpcId(requestId), method, Present(FakeBspServer.json(params)), extras = Absent)

  private def notification(methodAndParams: (String, String))(using Frame): JsonRpcNotification =
    val (method, params) = methodAndParams
    JsonRpcNotification(method, Present(FakeBspServer.json(params)), extras = Absent)
end CompileProgressTest
