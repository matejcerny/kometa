package tastyquery

import tastyquery.Contexts.Context
import tastyquery.Symbols.ClassTypeParamSymbol
import tastyquery.Types.Type

/** tasty-query's substitution of a class's type parameters, private to its package. */
object ClassTypeParams:
  def substitute(tpe: Type, from: List[ClassTypeParamSymbol], to: List[Type])(using Context): Type =
    tpe.substClassTypeParams(from, to)
