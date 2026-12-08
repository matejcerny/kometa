package kometa.sbt.domain

import kyo.*

/** BSP's `ScalaTestClassesItem`: the test classes to run in `target`, `*` for all. */
final case class TestClasses(target: BuildTargetId, classes: Chunk[String]) derives Schema, CanEqual
