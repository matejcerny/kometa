package kometa.tasty.domain

import kyo.*

/** A type, or a type tree's type, from a `.tasty` file. */
enum Type derives CanEqual:
  /** e.g. `scala.collection` */
  case PackageRef(name: Name)

  /** The type `prefix.name`; [[NoPrefix]] for a parameter or a local type. */
  case TypeRef(prefix: Type, name: Name)

  /** The term `prefix.name`, e.g. an object as a prefix. */
  case TermRef(prefix: Type, name: Name)

  /** `cls.this` */
  case This(cls: Type)

  /** `constructor[arguments]` */
  case Applied(constructor: Type, arguments: Chunk[Type])

  /** `>: low <: high` */
  case Bounds(low: Type, high: Type)

  /** `[parameters] =>> result` */
  case Lambda(parameters: Chunk[TypeParam], result: Type)

  case And(left: Type, right: Type)
  case Or(left: Type, right: Type)

  /** `=> result` */
  case ByName(result: Type)

  /** `element*`, a repeated parameter's type */
  case Repeated(element: Type)

  /** A literal type, e.g. `1` */
  case Literal(value: Constant)

  /** `parent { refinements }`; each refinement is a declaration without modifiers. */
  case Refined(parent: Type, refinements: Chunk[Member])

  /** `this` inside a refinement: the refined type itself */
  case RecThis

  /** `scrutinee match { cases }`; a case's type variables are [[TypeRef]]s without a prefix. */
  case Match(scrutinee: Type, cases: Chunk[MatchCase])

  case NoPrefix

  /** A type this reader doesn't decode, with its tag */
  case Unknown(tag: Int)
end Type

/** `case pattern => result` in a match type */
final case class MatchCase(pattern: Type, result: Type) derives CanEqual
