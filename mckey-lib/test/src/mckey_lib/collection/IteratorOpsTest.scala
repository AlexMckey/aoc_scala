package mckey_lib.collection

import mckey_lib.collection.IteratorOps.*
import utest.*

object IteratorOpsTest extends TestSuite:
  val tests = Tests {
    test("unfoldIterator / Iterator.iteropt / itercol") {
      assert(unfoldIterator(1)(n => Option.when(n < 4)(n + 1)).toList == List(1, 2, 3, 4))
      assert(Iterator.iteropt(1)(n => Option.when(n < 3)(n + 1)).toList == List(1, 2, 3))
      assert(Iterator.itercol(1) { case n if n < 3 => n + 1 }.toList == List(1, 2, 3))
    }

    test("minMap / maxMap / sumMap") {
      assert(mckey_lib.collection.minMap(List("a", "bbb", "cc").iterator)(_.length) == 1)
      assert(mckey_lib.collection.maxMap(List("a", "bbb", "cc").iterator)(_.length) == 3)
      assert(mckey_lib.collection.sumMap(List("a", "bbb", "cc").iterator)(_.length) == 6)
    }

    test("groupBy / groupMap / groupMapReduce / groupCount") {
      val data = List("aa", "b", "cc")

      assert(data.iterator.groupBy(_.length).view.mapValues(_.toList).toMap == Map(2 -> List("aa", "cc"), 1 -> List("b")))
      assert(data.iterator.groupMap(_.length)(_.head).view.mapValues(_.toList).toMap == Map(2 -> List('a', 'c'), 1 -> List('b')))
      assert(data.iterator.groupMapReduce(_.length)(_ => 1)(_ + _) == Map(2 -> 2, 1 -> 1))
      assert(data.iterator.groupCount(_.length) == Map(2 -> 2, 1 -> 1))
    }

    test("find helpers") {
      val data = List(1, 3, 4, 6).iterator
      assert(mckey_lib.collection.findFirst(data)(_ % 2 == 0) == 4)
      assert(mckey_lib.collection.findMap(List("a", "bb", "ccc").iterator)(s => Option.when(s.length == 2)(s)) == "bb")
      assert(mckey_lib.collection.findMapOpt(List("a", "bb").iterator)(s => Option.when(s.length == 3)(s)).isEmpty)
      assert(List(1, 2, 3).iterator.findCollect { case n if n > 1 => n * 10 } == 20)
    }

    test("collect/fold helpers") {
      assert(mckey_lib.collection.foldCollect(List(1, 2, 3, 4).iterator)(0) { case (acc, n) if n % 2 == 0 => acc + n } == 6)
      assert(mckey_lib.collection.sumCollect(List(1, 2, 3, 4).iterator) { case n if n > 2 => n.toLong } == 7L)
      assert(mckey_lib.collection.collectToSet(List(1, 2, 2, 3).iterator) { case n if n % 2 == 0 => n } == Set(2))
    }

    test("sequence helpers") {
      assert(List(1, 2, 3).iterator.slidingPairs.toList == List(1 -> 2, 2 -> 3))
      assert(List(1, 2, 3).iterator.last() == 3)
      assert(List(1, 2, 3).iterator.last(_ * 10) == 30)
      assert(List(1, 2, 3).iterator.nth(1) == 2)
      assert(List(1, 2, 3).iterator.nth(2, _ * 10) == 30)
    }

    test("take/count/zip helpers") {
      assert(List(1, 2, 3, 4).iterator.countUntil(_ == 3) == 2L)
      assert(List(1, 2, 3, 4).iterator.takeUntil(_ == 3).toList == List(1, 2))
      assert(List(1, 2, 3, 4).iterator.takeTo(_ == 3).toList == List(1, 2, 3))
      assert(List(1, 2, 3).iterator.zipWithTail.toList == List(1 -> 2, 2 -> 3))
      assert(List(1, 2, 3).iterator.zipWithPrev.toList == List(None -> 1, Some(1) -> 2, Some(2) -> 3))
    }

    test("Iterator.last / repeat") {
      assert(Iterator.last(1)(n => Option.when(n < 4)(n + 1)) == 4)
      assert(Iterator.repeat(List(1, 2)).take(5).toList == List(1, 2, 1, 2, 1))
      assert(!Iterator.repeat(List.empty[Int]).hasNext)
    }
  }
end IteratorOpsTest
