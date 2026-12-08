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

    test("triangular / triangularRoot") {
      assert(0L.triangular == 0L)
      assert(1L.triangular == 1L)
      assert(2L.triangular == 3L)
      assert(10L.triangular == 55L)
      assert(4294967295L.triangular == 9223372034707292160L)
      assertThrows[ArithmeticException](4294967296L.triangular)
      assertThrows[IllegalArgumentException]((-1L).triangular)

      assert(0L.triangularRoot == 0L)
      assert(1L.triangularRoot == 1L)
      assert(2L.triangularRoot == 1L)
      assert(3L.triangularRoot == 2L)
      assert(54L.triangularRoot == 9L)
      assert(55L.triangularRoot == 10L)
      assert(Long.MaxValue.triangularRoot == 4294967295L)
      assertThrows[IllegalArgumentException]((-1L).triangularRoot)

      for k <- Seq(1L, 2L, 8L, 14142135L, 50000000L, 1000000000L, 4294967295L) do
        val triangle = k.triangular
        assert(triangle.triangularRoot == k)
        assert((triangle - 1).triangularRoot == k - 1)

      val index = 100000000000000L.triangularRoot
      assert(index.triangular <= 100000000000000L)
      assert((index + 1).triangular > 100000000000000L)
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
