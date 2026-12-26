package kometa.tasty.domain

import kyo.*

/** What a class inherits from one ancestor. */
enum Inherited derives CanEqual:
  /** @param parent
    *   the ancestor's full name, e.g. `scala.collection.IterableOps`
    * @param root
    *   the class folder or jar holding its `.tasty` or class file
    * @param sourcePath
    *   its source file's path, as `Definitions.sourcePath` reads it; for Scala 2, its file name
    * @param members
    *   those the cap leaves, without the ones a nearer class declares
    * @param hidden
    *   how many more the cap cut
    */
  case From(parent: String, root: Path, sourcePath: Maybe[String], members: Chunk[Member], hidden: Int)

  /** An ancestor without a `.tasty` or Scala 2.13 class file: a Java or Scala 2.12 class, or one missing from the
    * classpath.
    */
  case NotRead(parent: String)
end Inherited
