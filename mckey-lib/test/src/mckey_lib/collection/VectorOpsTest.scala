package mckey_lib.collection

import mckey_lib.collection.VectorOps.*
import utest.*

object VectorOpsTest extends TestSuite:
  val tests = Tests {
    test("updatedWith / middle / get / getOrElse") {
      val vector = Vector(1, 2, 3)

      assert(vector.updatedWith(1)(_ * 10) == Vector(1, 20, 3))
      assert(vector.middle == 2)
      assert(vector.get(2) == Some(3))
      assert(vector.get(-1).isEmpty)
      assert(vector.getOrElse(5, 99) == 99)
    }

    test("splice replaces a range with inserted elements") {
      assert(Vector(1, 2, 3, 4).splice(1, 2, 9, 8) == Vector(1, 9, 8, 4))
      assert(Vector(1, 2).splice(2, 0, 3) == Vector(1, 2, 3))
      assertThrows[IllegalArgumentException](Vector(1, 2, 3).splice(1, -1, 9))
      assertThrows[IllegalArgumentException](Vector(1, 2, 3).splice(-1, 1, 9))
      assertThrows[IllegalArgumentException](Vector(1, 2, 3).splice(4, 1, 9))
    }

    test("groupWhen / selectSplit") {
      assert(Vector(1, 2, 4, 7, 8).groupWhen((a, b) => b - a <= 1) == Vector(Vector(1, 2), Vector(4), Vector(7, 8)))
      assert(Vector(1, 2, 0, 3, 4, 0, 5).selectSplit(_ != 0) == Vector(Vector(1, 2), Vector(3, 4), Vector(5)))
    }

    test("split1 / mapAcc / mapS / *") {
      assert(Vector(1, 2, 3).split1 == (1 -> Vector(2, 3)))
      assert(Vector(1, 2, 3).mapAcc(0)((sum, n) => (sum + n, sum + n)) == (6 -> Vector(1, 3, 6)))
      assert(Vector(1, 2, 3).mapS(0)((sum, n) => (sum + n, sum + n)) == Vector(1, 3, 6))
      assert(Vector(1, 2) * 3 == Vector(1, 2, 1, 2, 1, 2))
    }

    test("chunks / bichunk / toLongs") {
      val lines = Vector("a", "b", "", "c", "", "", "d")

      assert(lines.chunks == Vector(Vector("a", "b"), Vector("c"), Vector("d")))
      assert(Vector("", "", "a", "", "").chunks == Vector(Vector("a")))
      assert(Vector("", "").chunks.isEmpty)
      assert(Vector("a", "", "b").bichunk == (Vector("a") -> Vector("b")))
      assert(Vector("1", "2", "3").toLongs == Vector(1L, 2L, 3L))
    }
  }
end VectorOpsTest
