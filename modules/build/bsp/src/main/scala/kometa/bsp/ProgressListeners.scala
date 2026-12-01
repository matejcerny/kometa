package kometa.bsp

import kometa.bsp.CompileProgress.*
import kometa.bsp.ProgressListeners.*
import kometa.bsp.Protocol.*
import kyo.*

/** Routes task notifications to the running compile of the task's target, and logged errors to the running compile; sbt
  * omits their `originId`.
  */
final class ProgressListeners private (state: AtomicRef[State]):

  /** `body`'s result, with the errors sbt logged before its compile's reply. */
  def listen[A, S](originId: String, targets: Chunk[BuildTargetId], listener: CompileProgress => Unit < Async)(
      body: A < S
  )(using Frame): (A, Chunk[String]) < (S & Sync) =
    AtomicRef
      .init(Chunk.empty[String])
      .map: loggedErrors =>
        state
          .updateAndGet(_.added(Compile(originId, targets.toSet, listener, loggedErrors)))
          .andThen(Sync.ensure(state.updateAndGet(_.removed(originId)).unit)(body))
          .map(result => loggedErrors.get.map(result -> _))

  /** Call on each outgoing envelope before it's sent, so the compile's reply can retire it in wire order. */
  private[bsp] def sent(envelope: JsonRpcEnvelope)(using Frame): Unit < Sync =
    envelope match
      case JsonRpcRequest(id, "buildTarget/compile", Present(params), _) =>
        Structure.decode[CompileParams](params) match
          case Result.Success(compile) => state.updateAndGet(_.requested(id, compile.originId)).unit
          case _                       => ()
      case _ => ()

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
          if log.`type` == 1 && !log.message.contains('\n') && !tally.matches(log.message) then
            state.get.map:
              _.running match
                case Some(compile) => compile.loggedErrors.updateAndGet(_.append(log.message)).unit
                case None          => ()
          else ()
      case _ => ()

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
  final private case class Compile(
      originId: String,
      targets: Set[BuildTargetId],
      listener: CompileProgress => Unit < Async,
      loggedErrors: AtomicRef[Chunk[String]]
  )

  // sbt also logs each diagnostic, over several lines, and zinc's tally.
  private val tally = "\\S+ errors? found".r

  /** `compiles` oldest first; `requests` maps a compile request's ID to its `originId`; `tasks` maps a task ID to the
    * compile that claimed it.
    */
  final private case class State(
      compiles: Chunk[Compile],
      requests: Map[JsonRpcId, String],
      tasks: Map[String, Compile]
  ):
    def added(compile: Compile): State = copy(compiles = compiles.append(compile))

    def requested(requestId: JsonRpcId, originId: String): State =
      copy(requests = requests.updated(requestId, originId))

    def replied(requestId: JsonRpcId): State = requests.get(requestId).fold(this)(removed)

    def removed(originId: String): State =
      State(
        compiles.filterNot(_.originId == originId),
        requests.filterNot((_, requestOriginId) => requestOriginId == originId),
        tasks.filterNot((_, compile) => compile.originId == originId)
      )

    // sbt runs compiles in request order, so the oldest match owns it.
    def claimed(taskId: String, target: Maybe[BuildTargetId]): State =
      target.toOption.flatMap(target => compiles.find(_.targets.contains(target))) match
        case Some(compile) => copy(tasks = tasks.updated(taskId, compile))
        case None          => this

    def finished(taskId: String): State = copy(tasks = tasks.removed(taskId))

    // sbt runs compiles in request order, so the oldest unanswered one is running.
    def running: Option[Compile] = compiles.find(compile => requests.valuesIterator.contains(compile.originId))
  end State

  def init(using Frame): ProgressListeners < Sync =
    AtomicRef.init(State(Chunk.empty, Map.empty, Map.empty)).map(ProgressListeners(_))

  private def compiledTarget(task: TaskStartParams)(using Frame): Maybe[BuildTargetId] =
    (task.dataKind, task.data) match
      case (Present("compile-task"), Present(data)) =>
        Structure.decode[CompileTask](data) match
          case Result.Success(compileTask) => Present(compileTask.target)
          case _                           => Absent
      case _ => Absent
end ProgressListeners
