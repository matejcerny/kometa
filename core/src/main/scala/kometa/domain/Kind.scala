package kometa.domain

enum Kind derives CanEqual:
  case Class, Trait, Object, Enum, EnumCase, Method, Extension, Val, Var, Type, Given
