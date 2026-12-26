package kometa.scala213

import scala.annotation.unchecked.uncheckedVariance
import scala.language.existentials

/** Type members, literal types, refinements, existentials, annotated types and deprecations. */
abstract class TypeMembers[+A] {
  type Alias = List[Int]
  type Abstract
  type Bounded >: Null <: AnyRef
  type Constructor[X] = Map[X, Int]
  type HigherKinded[+X] <: Seq[X]
  final val int = -3
  final val long = 4L
  final val float = 1.5f
  final val double = 2.5
  final val char = 'c'
  final val boolean = true
  final val text = "$colon"
  final val cls = classOf[String]
  val literal: 42 = 42
  def structural: AnyRef { type T <: AnyRef; def get: T; val size: Int }
  def compound: Serializable with Cloneable
  def wildcard: Class[?]
  def boundedWildcard: Map[? <: Number, ? >: Null]
  def existential: Map[T, T] forSome { type T }
  def annotated: List[A @uncheckedVariance]
  @deprecated("use int", "1.0") def oldMethod: Int = 1
  @deprecated("use int", "1.0") val oldValue: Int = 1
  @deprecated("use Alias", "1.0") type OldType = Int
}

@deprecated("use TypeMembers", "1.0") class Old
