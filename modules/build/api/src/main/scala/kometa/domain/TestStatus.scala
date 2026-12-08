package kometa.domain

enum TestStatus derives CanEqual:
  case Passed, Failed, Cancelled

  /** sbt failed the request. */
  case Rejected(message: String)
