package kometa.tasty.fixture

/** Type arguments merged across a class's parents, read by `MembersTest`. */
trait Shelf[+A, +C]:
  def items: C = ???

trait Pile[+A] extends Shelf[A, Pile[A]]

trait Row[+A] extends Shelf[A, Row[A]]

trait StackOps[+A, +C] extends Shelf[A, C]

// `Pile` comes first in the linearization, but `Stack[A]` is the narrower view.
trait Stack[+A] extends StackOps[A, Stack[A]], Pile[A]

class Crate extends Stack[Int]

class Mixed extends Pile[Int], Row[Int]

trait Wide extends Shelf[Int, List[Any]]

trait Narrow extends Shelf[Int, List[String]]

// The same class with a narrower type argument is the narrower view.
class Lists extends Wide, Narrow

trait Coll[+A]

trait Bag[+A] extends Coll[A]

// TASTy passes a class to `CC` as a type lambda, e.g. `[X] =>> Bag[X]`.
trait CollOps[+A, +CC[_]]:
  def rebuilt[B](f: A => B): CC[B] = ???

trait CollLike[+A] extends CollOps[A, Coll]

// Neither `Bag` nor `Coll` is an ancestor, yet `Bag` is the narrower.
trait BagOps[+A] extends CollOps[A, Bag], CollLike[A]

// `CC`, passed as it is, is narrower than `[X] =>> Coll[X]` by its bound.
trait ToteOps[+A, +CC[X] <: Bag[X]] extends CollOps[A, CC], CollLike[A]

class Tree[K]:
  // Has its target's full name: the companion's class.
  type Node = Tree.Node[K]

  class Walker extends Shelf[K, Node]

object Tree:
  final class Node[K]

// The self type's view comes first; `Pile` is read for it but isn't an ancestor.
trait Tidy[+A] extends Shelf[A, Coll[A]]:
  self: Pile[A] =>
