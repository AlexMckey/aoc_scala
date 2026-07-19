package mckey_lib.ops

import mckey_lib.ops.IntegralOps.*
import utest.*

object IntegralOpsTest extends TestSuite:
  val tests = Tests {
    test("Pair.cross computes the 2D cross product") {
      assert(((3, 4) cross (5, -2)) == -26)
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

    test("extendedGcd returns bezout coefficients") {
      val (x, y, g) = IntegralOps.extendedGcd(54, 24)
      assert(g == 6)
      assert(54 * x + 24 * y == g || 54 * x + 24 * y == -g)
    }

    test("chineseRemainder solves classic system") {
      // x ≡ 2 (mod 3), x ≡ 3 (mod 5), x ≡ 2 (mod 7) → x = 23
      assert(IntegralOps.chineseRemainder(Seq(2L -> 3L, 3L -> 5L, 2L -> 7L)).contains(23L))
    }

    test("chineseRemainder rejects inconsistent system") {
      assert(IntegralOps.chineseRemainder(Seq(1L -> 4L, 2L -> 6L)).isEmpty)
    }

    test("chineseRemainder fails explicitly when Long intermediates overflow") {
      assertThrows[ArithmeticException](IntegralOps.chineseRemainder(Seq(0L -> 2L, 0L -> Long.MaxValue)))
    }
  }
end IntegralOpsTest
