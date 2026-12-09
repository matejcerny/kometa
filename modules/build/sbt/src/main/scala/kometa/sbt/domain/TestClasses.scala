package kometa.sbt.domain

import kometa.domain.ClassName
import kyo.*

/** BSP's `ScalaTestClassesItem`: the test classes to run in `target`, `ClassName.All` for all. */
final case class TestClasses(target: BuildTargetId, classes: Chunk[ClassName]) derives Schema, CanEqual
