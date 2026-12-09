package kometa.domain

/** A declaration without its body, e.g. `def flatMap[B](f: A => IO[B]): IO[B]`. */
opaque type Signature = String

object Signature:
  def apply(value: String): Signature = value

  given CanEqual[Signature, Signature] = CanEqual.derived

  extension (signature: Signature) def value: String = signature
