package mckey_lib.collection

import scala.collection.IterableOnce

extension [A](self: IterableOnce[A])

  /** Builds a frequency map for collection elements. */
  def toBag: Map[A, Int] =
    self.iterator.foldLeft(Map.empty[A, Int]): (acc, v) =>
      acc.updatedWith(v)(o => Some(o.fold(1)(_ + 1)))

  def collectToMultimap[B, C](pf: PartialFunction[A, (B, C)]): Map[B, Vector[C]] =
    self.iterator.foldLeft(Map.empty[B, Vector[C]]):
      foldDefined(_, _, pf): (acc, pair) =>
        val (b, c) = pair
        acc.updatedWith(b) {
          case None    => Some(Vector(c))
          case Some(v) => Some(v :+ c)
        }

  def toMultimap[B, C](using ABC: A <:< (B, C)): Map[B, Vector[C]] =
    self.iterator.foldLeft(Map.empty[B, Vector[C]]): (acc, a) =>
      val (b, c) = ABC(a)
      acc.updatedWith(b) {
        case None    => Some(Vector(c))
        case Some(v) => Some(v :+ c)
      }
