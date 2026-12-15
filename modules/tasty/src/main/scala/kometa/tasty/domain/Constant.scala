package kometa.tasty.domain

/** A literal's value, e.g. in the literal type `1L`. */
enum Constant derives CanEqual:
  case UnitValue, NullValue
  case BooleanValue(value: Boolean)
  case ByteValue(value: Byte)
  case ShortValue(value: Short)
  case CharValue(value: Char)
  case IntValue(value: Int)
  case LongValue(value: Long)
  case FloatValue(value: Float)
  case DoubleValue(value: Double)
  case StringValue(value: String)

  /** `classOf[cls]` */
  case ClassValue(cls: Type)
