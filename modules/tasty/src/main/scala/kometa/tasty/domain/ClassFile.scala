package kometa.tasty.domain

import kyo.*

/** A class file's parts that tell Scala 2 from Scala 3 and hold Scala 2's signature. */
final case class ClassFile(kind: ClassKind, sourceFile: Maybe[String], annotations: Chunk[ClassAnnotation])

/** What compiled a class file, as its attributes mark it. */
enum ClassKind derives CanEqual:
  /** Scala 2, with its signature in this file: the `ScalaSig` attribute */
  case Scala2

  /** Scala 3, with a `.tasty` file next to it: the `TASTY` attribute */
  case Scala3

  /** Scala, with the signature in another file, e.g. object `O`'s `O$.class`: only the `Scala` attribute */
  case ScalaArtifact

  /** No Scala marker, e.g. Java */
  case Other

/** A runtime-visible annotation of the class, e.g. `Lscala/reflect/ScalaSignature;`. */
final case class ClassAnnotation(descriptor: String, arguments: Chunk[(String, AnnotationValue)])

enum AnnotationValue:
  /** A string as the constant pool stores it: in modified UTF-8, where 0 is `0xC0 0x80`. */
  case Text(bytes: Span[Byte])

  case Values(values: Chunk[AnnotationValue])

  /** A value of another kind, unread; `tag` is its JVM tag, e.g. `I` for an `Int`. */
  case Other(tag: Char)
