package mckey_lib.collection

import mckey_lib.collection.IterableOps.*
import utest.*

object IterableOpsTest extends TestSuite:
  val tests = Tests {
    test("first / second / head2 / middle") {
      val data = List(10, 20, 30, 40, 50)

      assert(data.first == 10)
      assert(data.second == 20)
      assert(data.head2 == (10 -> 20))
      assert(data.middle == 30)
      assert(Vector(1, 2, 3, 4).middle == 3)
    }

    test("pairs / slidingPairs / allPairs") {
      val data = List(1, 2, 3, 4)

      assert(data.pairs == Vector(1 -> 2, 3 -> 4))
      assertThrows[IllegalArgumentException](List(1, 2, 3).pairs)
      assert(data.slidingPairs.toList == List(1 -> 2, 2 -> 3, 3 -> 4))
      assert(data.allPairs == Vector(1 -> 2, 2 -> 3, 3 -> 4, 1 -> 3, 2 -> 4, 1 -> 4))
    }

    test("cross / crossProduct") {
      assert(List(1, 2).cross(List("a", "b")).toList == List(1 -> "a", 1 -> "b", 2 -> "a", 2 -> "b"))
      assert(List(1, 2).crossProduct.toList == List(1 -> 1, 1 -> 2, 2 -> 1, 2 -> 2))
    }

    test("groupCount / countItems") {
      val words = List("aa", "b", "cc", "d", "ee")

      assert(words.groupCount(_.length) == Map(2 -> 3, 1 -> 2))
      assert(List("a", "b", "a").countItems == Map("a" -> 2, "b" -> 1))
    }
  }
end IterableOpsTest
