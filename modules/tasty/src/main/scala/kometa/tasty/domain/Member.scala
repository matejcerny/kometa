package kometa.tasty.domain

import kometa.domain.SourceLine
import kyo.*

/** The definitions of a package in a `.tasty` file.
  *
  * @param name
  *   e.g. `kyo`
  */
final case class Package(name: String, members: Chunk[Member]) derives CanEqual

/** A definition from a `.tasty` file, without its body. */
enum Member derives CanEqual:
  def name: Name
  def modifiers: Set[Modifier]

  /** The line of its name; Absent when the file doesn't record it. */
  def line: Maybe[SourceLine]

  /** A class, trait, or object's class, e.g. `Chunk$`; `members` include its parameters as [[ValDef]]s and its
    * constructors, named `<init>`.
    *
    * @param selfType
    *   `T` for `self: T =>`; its own type for `self =>` and for an object
    */
  case Class(
      name: Name,
      modifiers: Set[Modifier],
      typeParams: Chunk[TypeParam],
      parents: Chunk[Type],
      selfType: Maybe[Type],
      members: Chunk[Member],
      line: Maybe[SourceLine]
  )

  /** `rhs` is the alias, or [[Type.Bounds]] for an abstract type or a bounded opaque type, inside a [[Type.Lambda]]
    * when it has type parameters.
    */
  case TypeDef(name: Name, modifiers: Set[Modifier], rhs: Type, line: Maybe[SourceLine])

  case ValDef(name: Name, modifiers: Set[Modifier], tpe: Type, line: Maybe[SourceLine])

  case DefDef(
      name: Name,
      modifiers: Set[Modifier],
      paramClauses: Chunk[ParamClause],
      result: Type,
      line: Maybe[SourceLine]
  )
end Member

/** @param bounds
  *   [[Type.Bounds]], or a [[Type.Lambda]] for a higher-kinded parameter
  */
final case class TypeParam(name: Name, modifiers: Set[Modifier], bounds: Type) derives CanEqual

final case class TermParam(name: Name, modifiers: Set[Modifier], tpe: Type) derives CanEqual

enum ParamClause derives CanEqual:
  case Types(params: Chunk[TypeParam])

  /** Empty for `()` */
  case Terms(params: Chunk[TermParam])
