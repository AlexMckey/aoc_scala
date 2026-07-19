package mckey_lib.collection

import mckey_lib.number.given
import scala.collection.AbstractIterator
import scala.collection.mutable
import scala.compiletime.uninitialized

object IteratorOps:
  def unfoldIterator[T](init: T)(next: T => Option[T]): Iterator[T] =
    Iterator(init) ++ Iterator.unfold(init)(next(_).map(x => (x, x)))

  extension [A](self: Iterator[A])
    @deprecated("Use the package-level minMap extension", "collection API consolidation")
    def minMap(f: A => Long): Long =
      mckey_lib.collection.minMap(self)(f)

    @deprecated("Use the package-level maxMap extension", "collection API consolidation")
    def maxMap(f: A => Long): Long =
      mckey_lib.collection.maxMap(self)(f)

    @deprecated("Use the package-level sumMap extension", "collection API consolidation")
    def sumMap[N: Numeric as N](f: A => N): N =
      mckey_lib.collection.sumMap(self)(f)

    def groupBy[K](key: A => K): Map[K, Iterator[A]] =
      groupMap(key)(identity)

    def groupMap[K, B](key: A => K)(f: A => B): Map[K, Iterator[B]] =
      val groups = mutable.Map.empty[K, mutable.ArrayBuffer[B]]
      self.foreach: a =>
        groups.getOrElseUpdate(key(a), mutable.ArrayBuffer.empty) += f(a)
      groups.view.mapValues(_.iterator).toMap

    def groupMapReduce[K, B](key: A => K)(f: A => B)(reduce: (B, B) => B): Map[K, B] =
      val groups = mutable.Map.empty[K, B]
      self.foreach: a =>
        val k = key(a)
        val b = f(a)
        groups.updateWith(k)(_.map(reduce(_, b)).orElse(Some(b)))
      groups.toMap

    def groupCount[K](key: A => K): Map[K, Int] = self.groupMapReduce(key)(_ => 1)(_ + _)

    @deprecated("Use the package-level findFirst extension", "collection API consolidation")
    def findFirst(f: A => Boolean): A =
      mckey_lib.collection.findFirst(self)(f)

    @deprecated("Use the package-level findMap extension", "collection API consolidation")
    def findMap[B](f: A => Option[B]): B =
      mckey_lib.collection.findMap(self)(f)

    @deprecated("Use the package-level findMapOpt extension", "collection API consolidation")
    def findMapOpt[B](f: A => Option[B]): Option[B] =
      mckey_lib.collection.findMapOpt(self)(f)

    def findCollect[B](f: PartialFunction[A, B]): B =
      mckey_lib.collection.findMap(self)(f.lift)

    @deprecated("Use the package-level foldCollect extension", "collection API consolidation")
    def foldCollect[B](z: B)(pf: PartialFunction[(B, A), B]): B =
      mckey_lib.collection.foldCollect(self)(z)(pf)

    @deprecated("Use the package-level sumCollect extension", "collection API consolidation")
    def sumCollect(pf: PartialFunction[A, Long]): Long =
      mckey_lib.collection.sumCollect(self)(pf)

    @deprecated("Use the package-level collectToSet extension", "collection API consolidation")
    def collectToSet[B](pf: PartialFunction[A, B]): Set[B] =
      mckey_lib.collection.collectToSet(self)(pf)

    def slidingPairs: Iterator[(A, A)] = self.sliding(2).map(a => a.head -> a.tail.head)

    def last(): A =
      var result = self.next()
      while self.hasNext do result = self.next()
      result

    def last[B](f: A => B): B = f(last())

    def nth(n: Int): A = self.drop(n).next()

    def nth[B](n: Int, f: A => B): B = f(nth(n))

    def countUntil(p: A => Boolean): Long =
      var result = 0L
      while self.hasNext && !p(self.next()) do result = result + 1
      result

    /** Takes until but excluding when a predicate matches. */
    def takeUntil(p: A => Boolean): Iterator[A] = self.takeWhile(a => !p(a))

    /** Takes until and including when a predicate matches. */
    def takeTo(p: A => Boolean): Iterator[A] = new AbstractIterator[A]:
      private var hd: A              = uninitialized
      private var hdDefined: Boolean = false
      private var tail: Iterator[A]  = self

      def hasNext: Boolean = hdDefined || tail.hasNext && {
        hd = tail.next()
        hdDefined = true
        if p(hd) then tail = Iterator.empty
        true
      }

      def next(): A = if hasNext then
        hdDefined = false
        hd
      else Iterator.empty.next()

    def zipWithTail: Iterator[(A, A)] =
      if self.hasNext
      then
        new AbstractIterator[(A, A)]:
          private var prev: A = self.next()

          override def hasNext: Boolean = self.hasNext

          override def next(): (A, A) =
            val cur = self.next()
            val ret = (prev, cur)
            prev = cur
            ret
      else
        Iterator.empty

    /*def zipTail: Iterator[(A, A)] = {
      it.sliding(2).map({ case Seq(a, b) => (a, b) }) // simpler but slower (by ~3s)
    }*/

    def zipWithPrev: Iterator[(Option[A], A)] =
      new AbstractIterator[(Option[A], A)]:
        private var prevOption: Option[A] = None

        override def hasNext: Boolean = self.hasNext

        override def next(): (Option[A], A) =
          val cur = self.next()
          val ret = (prevOption, cur)
          prevOption = Some(cur)
          ret

  extension (self: Iterator.type)
    def iteropt[A](init: A)(f: A => Option[A]): Iterator[A] =
      Iterator.single(init) ++ Iterator.unfold(init): a =>
        f(a).map(a => (a, a))

    def itercol[A](init: A)(f: PartialFunction[A, A]): Iterator[A] =
      Iterator.single(init) ++ Iterator.unfold(init): a =>
        f.unapply(a).map(a => (a, a))

    def last[A](init: A)(f: A => Option[A]): A =
      iteropt(init)(f).last()

    def repeat[A](values: Iterable[A]): Iterator[A] =
      if values.isEmpty then Iterator.empty
      else Iterator.continually(values.iterator).flatten
