package kometa.bsp

import kometa.bsp.CompileProgress.*
import kometa.bsp.ProgressListeners.*
import kometa.bsp.Protocol.*
import kyo.*

/** Routes task notifications to the running compile of the task's target, and log messages to the running compile or
  * test; sbt omits their `originId`.
  */
final class ProgressListeners private (state: AtomicRef[State]):

  /** `body`'s result, with the errors sbt logged before its compile's reply. */
  def listen[A, S](originId: String, targets: Chunk[BuildTargetId], listener: CompileProgress => Unit < Async)(
      body: A < S
  )(using Frame): (A, Chunk[String]) < (S & Sync) =
    AtomicRef
      .init(Chunk.empty[String])
      .map: loggedErrors =>
        tracked(Run.Compile(originId, targets.toSet, listener, loggedErrors))(body)
          .map(result => loggedErrors.get.map(result -> _))

  /** `body`'s result, with every line sbt logged before its test's reply. */
  def listenTest[A, S](originId: String, listener: LogLine => Unit < Async)(body: A < S)(using
      Frame
  ): (A, Chunk[LogLine]) < (S & Sync) =
    AtomicRef
      .init(Chunk.empty[LogLine])
      .map: logged =>
        tracked(Run.Test(originId, listener, logged))(body).map(result => logged.get.map(result -> _))

  /** Call on each outgoing envelope in wire order, so routing and retiring follow the order sbt runs requests. */
  private[bsp] def sent(envelope: JsonRpcEnvelope)(using Frame): Unit < Sync =
    envelope match
      case JsonRpcRequest(id, "buildTarget/compile", Present(params), _) =>
        requested[CompileParams](id, params)(_.originId)
      case JsonRpcRequest(id, "buildTarget/test", Present(params), _) => requested[TestParams](id, params)(_.originId)
      case _                                                          => ()

  private[bsp] def deliver(envelope: JsonRpcEnvelope)(using Frame): Unit < Async =
    envelope match
      // The caller's cleanup runs later, after the reader may have routed the next compile's tasks.
      case JsonRpcResponse(id, _, _, _)                               => state.updateAndGet(_.replied(id)).unit
      case JsonRpcMalformedMessage(Present(id), _, _)                 => state.updateAndGet(_.replied(id)).unit
      case JsonRpcNotification("build/taskStart", Present(params), _) =>
        decoded[TaskStartParams](params): task =>
          state
            .updateAndGet(_.claimed(task.taskId.id, compiledTarget(task)))
            .map(current => send(current, task.taskId.id, Started(task.taskId.id, task.message)))
      case JsonRpcNotification("build/taskProgress", Present(params), _) =>
        decoded[TaskProgressParams](params): task =>
          state.get.map: current =>
            send(current, task.taskId.id, Progressed(task.taskId.id, task.message, task.progress, task.total))
      case JsonRpcNotification("build/taskFinish", Present(params), _) =>
        decoded[TaskFinishParams](params): task =>
          state
            .getAndUpdate(_.finished(task.taskId.id))
            .map(previous => send(previous, task.taskId.id, Finished(task.taskId.id, task.message)))
      case JsonRpcNotification("build/logMessage", Present(params), _) =>
        decoded[LogMessageParams](params): log =>
          state.get.map:
            _.running match
              case Some(Run.Compile(_, _, _, loggedErrors))
                  if log.`type` == 1 && !log.message.contains('\n') && !tally.matches(log.message) =>
                loggedErrors.updateAndGet(_.append(log.message)).unit
              case Some(Run.Test(_, listener, logged)) =>
                val line = LogLine(logLevel(log.`type`), BspClient.uncolored(log.message))
                logged.updateAndGet(_.append(line)).andThen(listener(line))
              case _ => ()
      case _ => ()

  private def tracked[A, S](run: Run)(body: A < S)(using Frame): A < (S & Sync) =
    state.updateAndGet(_.added(run)).andThen(Sync.ensure(state.updateAndGet(_.removed(run.originId)).unit)(body))

  private def requested[A: Schema](requestId: JsonRpcId, params: Structure.Value)(originId: A => String)(using
      Frame
  ): Unit < Sync =
    Structure.decode[A](params) match
      case Result.Success(request) => state.updateAndGet(_.requested(requestId, originId(request))).unit
      case _                       => ()

  private def decoded[A: Schema](params: Structure.Value)(deliver: A => Unit < Async)(using Frame): Unit < Async =
    Structure.decode[A](params) match
      case Result.Success(task) => deliver(task)
      case _                    => ()

  private def send(current: State, taskId: String, event: CompileProgress): Unit < Async =
    current.tasks.get(taskId) match
      case Some(compile) => compile.listener(event)
      case None          => ()
end ProgressListeners

object ProgressListeners:
  private enum Run:
    case Compile(
        originId: String,
        targets: Set[BuildTargetId],
        listener: CompileProgress => Unit < Async,
        loggedErrors: AtomicRef[Chunk[String]]
    )
    case Test(originId: String, listener: LogLine => Unit < Async, logged: AtomicRef[Chunk[LogLine]])

    def originId: String

  // sbt also logs each diagnostic, over several lines, and zinc's tally.
  private val tally = "\\S+ errors? found".r

  /** `runs` are the registered runs; `requests` the sent, unanswered ones with their request IDs, in wire order;
    * `tasks` maps a task ID to the compile that claimed it.
    */
  final private case class State(
      runs: Chunk[Run],
      requests: Chunk[(JsonRpcId, Run)],
      tasks: Map[String, Run.Compile]
  ):
    def added(run: Run): State = copy(runs = runs.append(run))

    def requested(requestId: JsonRpcId, originId: String): State =
      runs.find(_.originId == originId).fold(this)(run => copy(requests = requests.append(requestId -> run)))

    def replied(requestId: JsonRpcId): State =
      requests.collectFirst { case (`requestId`, run) => run.originId }.fold(this)(removed)

    def removed(originId: String): State =
      State(
        runs.filterNot(_.originId == originId),
        requests.filterNot((_, run) => run.originId == originId),
        tasks.filterNot((_, compile) => compile.originId == originId)
      )

    // sbt runs compiles in request order, so the first sent match owns it.
    def claimed(taskId: String, target: Maybe[BuildTargetId]): State =
      val owner = target.toOption.flatMap: target =>
        requests.collectFirst { case (_, compile: Run.Compile) if compile.targets.contains(target) => compile }
      owner match
        case Some(compile) => copy(tasks = tasks.updated(taskId, compile))
        case None          => this

    def finished(taskId: String): State = copy(tasks = tasks.removed(taskId))

    // sbt runs requests in order, so the first sent and unanswered one is running.
    def running: Option[Run] = requests.headOption.map((_, run) => run)
  end State

  def init(using Frame): ProgressListeners < Sync =
    AtomicRef.init(State(Chunk.empty, Chunk.empty, Map.empty)).map(ProgressListeners(_))

  private def logLevel(messageType: Int): LogLevel = messageType match
    case 1 => LogLevel.Error
    case 2 => LogLevel.Warning
    case 3 => LogLevel.Info
    case _ => LogLevel.Log

  private def compiledTarget(task: TaskStartParams)(using Frame): Maybe[BuildTargetId] =
    (task.dataKind, task.data) match
      case (Present("compile-task"), Present(data)) =>
        Structure.decode[CompileTask](data) match
          case Result.Success(compileTask) => Present(compileTask.target)
          case _                           => Absent
      case _ => Absent
end ProgressListeners
