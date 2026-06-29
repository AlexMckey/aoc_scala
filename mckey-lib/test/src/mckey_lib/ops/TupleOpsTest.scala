package mckey_lib.ops

import mckey_lib.ops.TupleOps.*
import utest.*

object TupleOpsTest extends TestSuite:
  val tests = Tests {
    test("Tuple2 fold / lmap / rmap / bimap") {
      val tuple = 2 -> "abc"

      assert(tuple.fold((a, b) => a + b.length) == 5)
      assert(tuple.lmap(_ * 3) == (6 -> "abc"))
      assert(tuple.rmap(_.length) == (2 -> 3))
      assert(tuple.bimap(_ + 1, _.toUpperCase) == (3 -> "ABC"))
    }

    test("Pair ops: map1 / sum / difference / product") {
      val pair = 3 -> 5

      assert(pair.map1(_ * 2) == (6 -> 10))
      assert(pair.sum == 8)
      assert(pair.difference == 2)
      assert(pair.product == 15)
    }

    test("Triple ops: set / get") {
      val triple = (1, 2, 3)

      assert(triple.set(0, 9) == (9, 2, 3))
      assert(triple.set(1, 9) == (1, 9, 3))
      assert(triple.set(2, 9) == (1, 2, 9))
      assert(triple.get(1) == 2)
    }

    test("Tuple.toSet collects tuple elements") {
      assert((1, "a", true).toSet == Set(1, "a", true))
    }
  }
end TupleOpsTest
