package kometa.tasty.domain

import kyo.*

/** A definition and its companion, as one `.tasty` or Scala 2.13 class file declares them.
  *
  * @param sourcePath
  *   the source file's path, as `Definitions.sourcePath` reads it; for Scala 2, its file name
  * @param owners
  *   the class, trait or type first, then its companion object; empty when the file has neither
  */
final case class OwnMembers(sourcePath: Maybe[String], owners: Chunk[Owner]) derives CanEqual

/** A class, trait, object or type, with the members it declares.
  *
  * @param definition
  *   a [[Member.Class]], an object's included, or a [[Member.TypeDef]]
  * @param constructors
  *   none for an object, nor for a trait without parameters
  * @param members
  *   every overload, without artifact, private, constructor or `$default$` members, nor synthetic ones unless asked; a
  *   type's are its companion's extensions on it
  */
final case class Owner(definition: Member, constructors: Chunk[Member.DefDef], members: Chunk[Member]) derives CanEqual
