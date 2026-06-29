package mckey_lib.ops

import mckey_lib.ops.IntOps.*
import utest.*

object IntOpsTest extends TestSuite:
  val tests = Tests {
    test("%% / posMod return a non-negative remainder without overflow") {
      assert((-1 %% 5) == 4)
      assert(posMod(-7, 5) == 3)
      assert((Int.MaxValue - 1) %% Int.MaxValue == Int.MaxValue - 1)
      assertThrows[IllegalArgumentException](1 %% 0)
      assertThrows[IllegalArgumentException](1 %% -5)
    }

    test(">=< checks ranges") {
      assert(3 >=< 5)
      assert(!(5 >=< 5))
      assert(5 >=< (2 -> 8))
      assert(!(1 >=< (2 -> 8)))
    }

    test("|| / /^ / divMod") {
      assert((0 || 7) == 7)
      assert((3 || 7) == 3)
      assert((10 /^ 3) == 4)
      assert((Int.MaxValue /^ 2) == 1073741824)
      assert((-5 /^ 2) == -2)
      assertThrows[IllegalArgumentException](1 /^ 0)
      assert((17 divMod 5) == (3 -> 2))
    }

    test("odd / even / mid") {
      assert(3.odd)
      assert((-3).odd)
      assert(!3.even)
      assert(4.even)
      assert((2 mid 8) == 5)
    }

    test("gcd / lcm / big / *<") {
      assert((18 gcd 24) == 6)
      assert((-18 gcd 24) == 6)
      assert((6 lcm 8) == 24)
      assert((0 lcm 0) == 0)
      assert((-6 lcm 8) == 24)
      assert(42.big == BigInt(42))
      assert((100000 *< 100000) == 10000000000L)
    }

    test("modular operators use IntMod") {
      given IntMod = IntMod(5)

      assert((3 +% 4) == 2)
      assert((3 +%% 4) == 2)
      assert((3 -% 4) == -1)
      assert((3 -%% 4) == 4)
    }

    test("BigInt.unapply parses safely") {
      assert(BigInt.unapply("123") == Some(BigInt(123)))
      assert(BigInt.unapply("bad").isEmpty)
    }
  }
end IntOpsTest
