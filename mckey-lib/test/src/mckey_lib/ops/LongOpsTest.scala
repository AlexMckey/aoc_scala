package mckey_lib.ops

import mckey_lib.ops.LongOps.*
import utest.*

object LongOpsTest extends TestSuite:
  val tests = Tests {
    test("%% returns a non-negative remainder without overflow") {
      assert((-1L %% 5) == 4)
      assert((-7L %% 5L) == 3L)
      assert((Long.MaxValue - 1) %% Long.MaxValue == Long.MaxValue - 1)
      assertThrows[IllegalArgumentException](1L %% 0L)
      assertThrows[IllegalArgumentException](1L %% -5L)
    }

    test(">=< / || / /% / |-|") {
      assert(3L >=< 5L)
      assert(!(5L >=< 5L))
      assert((0L || 7L) == 7L)
      assert((3L || 7L) == 3L)
      assert((17L /% 5L) == (3L -> 2L))
      assert((10L |-| 3L) == 7L)
    }

    test("** / digits") {
      assert((2L ** 0) == 1L)
      assert((2L ** 3) == 8L)
      assert((7L ** 19) == 11398895185373143L)
      assertThrows[ArithmeticException](Long.MaxValue ** 2)
      assertThrows[IllegalArgumentException](2L ** -1)
      assert(0L.digits == 1)
      assert(12345L.digits == 5)
      assert((-12345L).digits == 5)
      assert(Long.MinValue.digits == 19)
    }

    test("gcd / lcm / modInv / big") {
      assert((18L gcd 24L) == 6L)
      assert((-18L gcd 24L) == 6L)
      assert((6L lcm 8L) == 24L)
      assert((0L lcm 0L) == 0L)
      assert((-6L lcm 8L) == 24L)
      assert(3L.modInv(11L) == 4L)
      assert(42L.big == BigInt(42))
    }
  }
end LongOpsTest
