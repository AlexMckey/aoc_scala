package mckey_lib.collection

import mckey_lib.Pair

object IterableOps:
  extension [A](self: Iterable[A])
    def first: A = self.head
    def second: A = self.tail.head

    def head2: Pair[A] = first -> second

    def pairs: Iterable[Pair[A]] =
      self.iterator
        .grouped(2)
        .map:
          case Seq(a, b) => a -> b
          case _         => throw new IllegalArgumentException("pairs requires an even number of elements")
        .toVector

    def slidingPairs: Iterable[Pair[A]] = if self.isEmpty then Nil else self.zip(self.tail)

    def allPairs: Vector[Pair[A]] = self.tails.toVector.tail.flatMap(self.zip)

    def middle: A = self.drop(self.size / 2).head

    def cross[B](other: Iterable[B]): Iterable[(A, B)] =
      self.flatMap(a => other.map(a -> _))

    def crossProduct: Iterable[Pair[A]] =
      self.flatMap(a => self.map(a -> _))

    def groupCount[K](key: A => K): Map[K, Int] =
      self.groupMapReduce(key)(_ => 1)(_ + _)

    def countItems: Map[A, Int] = groupCount(identity)
//      self.iterator.foldLeft(Map.empty[A, Int] withDefaultValue 0):
//        (acc, p) => acc + (p -> (acc(p) + 1))

  extension [A](self: IndexedSeq[A])
    def middle: A = self(self.size / 2)
