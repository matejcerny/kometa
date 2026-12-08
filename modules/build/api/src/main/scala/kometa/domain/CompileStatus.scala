package kometa.domain

enum CompileStatus derives CanEqual:
  case Ok, Error, Cancelled

  /** sbt failed the request; sbt 1.x reports compile errors this way. */
  case Failed(message: String)
