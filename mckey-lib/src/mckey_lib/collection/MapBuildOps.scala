package mckey_lib.collection

import scala.collection.IterableOnce

extension [A](self: IterableOnce[A])

  def mapToMap[B, C](f: A => (B, C)): Map[B, C] =
    self.iterator.foldLeft(Map.empty[B, C])((acc, a) => acc + f(a))

  def mapTo[B](f: A => B): Map[A, B] =
    self.iterator.foldLeft(Map.empty[A, B])((acc, a) => acc + (a -> f(a)))

  def collectToMap[B, C](pf: PartialFunction[A, (B, C)]): Map[B, C] =
    self.iterator.foldLeft(Map.empty[B, C])(foldDefined(_, _, pf)(_ + _))

  def sumToMap[B, C: Numeric as N](f: A => (B, C)): Map[B, C] =
    self.iterator.foldLeft(Map.empty[B, C]): (acc, a) =>
      val (b, c) = f(a)
      acc.updatedWith(b)(_.map(N.plus(_, c)).orElse(Some(c)))
