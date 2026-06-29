package mckey_lib.collection

import mckey_lib.number.*

import scala.collection.IterableOnce

extension [A](self: IterableOnce[A])

  def foldCollect[B](z: B)(pf: PartialFunction[(B, A), B]): B =
    self.iterator.foldLeft(z): (b, a) =>
      pf.applyOrElse(b -> a, (_: (B, A)) => b)

  def sumCollect[B: Numeric as N](pf: PartialFunction[A, B]): B =
    self.iterator.foldLeft(N.zero)(foldDefined(_, _, pf)(N.plus))

  def minCollect[B: {Numeric as N, Extrema as X}](pf: PartialFunction[A, B]): B =
    self.iterator.foldLeft(X.max)(foldDefined(_, _, pf)(N.min))

  def collectToSet[B](pf: PartialFunction[A, B]): Set[B] =
    self.iterator.foldLeft(Set.empty[B])(foldDefined(_, _, pf)(_ + _))
