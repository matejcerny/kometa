package kometa.scala213

import scala.reflect.macros.blackbox

object Macros {
  def constant(context: blackbox.Context): context.Expr[Int] = {
    import context.universe._
    context.Expr[Int](Literal(Constant(1)))
  }
}
