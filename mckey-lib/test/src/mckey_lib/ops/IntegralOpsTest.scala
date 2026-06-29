package mckey_lib.ops

import mckey_lib.ops.IntegralOps.*
import utest.*

object IntegralOpsTest extends TestSuite:
  val tests = Tests {
    test("Pair.cross computes the 2D cross product") {
      assert(((3, 4) cross (5, -2)) == -26)
    }

    test("shoelace computes polygon area") {
      val square = Vector((0, 0), (4, 0), (4, 3), (0, 3))

      assert(0.shoelace(square) == 12)
    }

    test("picks applies Pick's theorem") {
      assert(0.picks(interior = 6, boundary = 8) == 9)
    }

    test("gcd / lcm") {
      assert(0.gcd(54, 24) == 6)
      assert(0.gcd(-54, 24) == 6)
      assert(0.lcm(6, 8) == 24)
      assert(0.lcm(0, 0) == 0)
      assert(0.lcm(-6, 8) == 24)
      assert(0.lcm(List(4, 6, 10)) == 60)
      assert(0.lcm(List(0, 0, 5)) == 0)
    }
  }
end IntegralOpsTest
