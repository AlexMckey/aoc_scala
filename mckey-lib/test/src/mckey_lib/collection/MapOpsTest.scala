package mckey_lib.collection

import mckey_lib.collection.MapOps.*
import utest.*

object MapOpsTest extends TestSuite:
  val tests = Tests {
    test("swap exchanges unique keys and values") {
      assert(Map("a" -> 1, "b" -> 2).swap == Some(Map(1 -> "a", 2 -> "b")))
      assert(Map("a" -> 1, "b" -> 1).swap.isEmpty)
    }

    test("mapAt updates an existing key and ignores a missing key") {
      val map = Map("a" -> 1)

      assert(map.mapAt("a")(_ + 1) == Map("a" -> 2))
      assert(map.mapAt("b")(_ + 1) == map)
    }

    test("plusAt inserts or sums a value") {
      assert(Map("a" -> 1).plusAt("a", 3) == Map("a" -> 4))
      assert(Map("a" -> 1).plusAt("b", 3) == Map("a" -> 1, "b" -> 3))
    }

    test("union / minus work with Set values") {
      val map = Map("a" -> Set(1, 2))

      assert(map.union("a", 3) == Map("a" -> Set(1, 2, 3)))
      assert(map.union("b", 4) == Map("a" -> Set(1, 2), "b" -> Set(4)))
      assert(map.minus("a", 2) == Map("a" -> Set(1)))
      assert(Map("a" -> Set(1)).minus("a", 1).isEmpty)
    }

    test("append adds an element to a Vector value") {
      assert(Map("a" -> Vector(1)).append("a", 2) == Map("a" -> Vector(1, 2)))
      assert(Map("a" -> Vector(1)).append("b", 3) == Map("a" -> Vector(1), "b" -> Vector(3)))
    }
  }
end MapOpsTest
