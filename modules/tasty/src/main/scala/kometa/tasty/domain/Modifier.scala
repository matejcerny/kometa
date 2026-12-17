package kometa.tasty.domain

/** A definition's modifier, or [[Deprecated]] for a `@deprecated` annotation; `private[x]` reads as [[Private]] and
  * [[Qualified]], `protected[x]` as [[Protected]].
  */
enum Modifier derives CanEqual:
  case Private, Protected, Abstract, Final, Sealed, Case, Implicit, Given, Erased, Lazy, Override, Inline,
    InlineProxy, Macro, Opaque, Static, Object, Trait, Transparent, Infix, Enum, Local, Synthetic, Artifact, Mutable,
    FieldAccessor, CaseAccessor, Covariant, Contravariant, HasDefault, Stable, Extension, ParamSetter, ParamAlias,
    Exported, Open, Invisible, Tracked, Into, Deprecated, Qualified
