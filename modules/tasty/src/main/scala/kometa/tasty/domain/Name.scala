package kometa.tasty.domain

import kyo.*

/** An entry of a TASTy file's name table. */
enum Name derives CanEqual:
  case Simple(value: String)

  /** `prefix.selector` */
  case Qualified(prefix: Name, selector: Name)

  /** `prefix$$selector`, Scala 2's private names */
  case Expanded(prefix: Name, selector: Name)

  /** `prefix$selector` */
  case ExpandPrefix(prefix: Name, selector: Name)

  /** `underlying<separator><number>`, e.g. `x$1` */
  case Unique(underlying: Maybe[Name], separator: String, number: Int)

  /** The method returning the default of `underlying`'s parameter number `index`, 0-based. */
  case DefaultGetter(underlying: Name, index: Int)

  case SuperAccessor(underlying: Name)
  case InlineAccessor(underlying: Name)

  /** The class of object `underlying` */
  case ObjectClass(underlying: Name)

  /** The method keeping an inline method's body */
  case BodyRetainer(underlying: Name)

  /** A possibly overloaded method with its erased signature; `target` is its `@targetName`, else `original`. */
  case Signed(original: Name, target: Name, result: Name, parameters: Chunk[ParamSig])

  /** A tag this reader doesn't know */
  case Unknown(tag: Int)

  /** As the compiler prints it, e.g. `copy$default$1`; `?` for an unknown tag. */
  def show: String = this match
    case Simple(value)                         => value
    case Qualified(prefix, selector)           => s"${prefix.show}.${selector.show}"
    case Expanded(prefix, selector)            => s"${prefix.show}$$$$${selector.show}"
    case ExpandPrefix(prefix, selector)        => s"${prefix.show}$$${selector.show}"
    case Unique(underlying, separator, number) => s"${underlying.fold("")(_.show)}$separator$number"
    case DefaultGetter(underlying, index)      => s"${underlying.show}$$default$$${index + 1}"
    case SuperAccessor(underlying)             => s"super$$${underlying.show}"
    case InlineAccessor(underlying)            => s"inline$$${underlying.show}"
    case ObjectClass(underlying)               => s"${underlying.show}$$"
    case BodyRetainer(underlying)              => s"${underlying.show}$$retainedBody"
    case Signed(original, _, _, _)             => original.show
    case Unknown(_)                            => "?"
end Name

/** A parameter section's part of a method's erased signature. */
enum ParamSig derives CanEqual:
  case TypeParameters(count: Int)

  /** @param erasure
    *   the parameter's erased type, e.g. `scala.Int`
    */
  case Term(erasure: Name)
