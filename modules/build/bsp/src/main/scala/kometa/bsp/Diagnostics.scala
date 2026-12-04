package kometa.bsp

import kyo.*

/** BSP's `ScalaTestClassesItem`: the test classes to run in `target`, `*` for all. */
final case class TestClasses(target: BuildTargetId, classes: Chunk[String]) derives Schema, CanEqual

/** A `build/taskStart`, `build/taskProgress` or `build/taskFinish` of a compile. */
enum CompileProgress derives CanEqual:
  case Started(taskId: String, message: Maybe[String])
  case Progressed(taskId: String, message: Maybe[String], progress: Maybe[Long], total: Maybe[Long])
  case Finished(taskId: String, message: Maybe[String])

  def message: Maybe[String]
