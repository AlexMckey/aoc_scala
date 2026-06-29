package mckey_lib.aoc_sol

import mckey_lib.aoc_sol.execution.*
import utest.*

object TimeAndMemoryTest extends TestSuite:
  val tests = Tests {
    test("Long.inMB converts bytes to megabytes") {
      assert((1048576L.inMB - 1.0).abs < 1e-9)
    }

    test("time returns a result and non-negative elapsed time") {
      val (result, elapsed) = time(21 * 2)

      assert(result == 42)
      assert(elapsed >= 0L)
    }

    test("memory returns a result and a memory measurement") {
      val (result, used) = memory(Vector.fill(10)(1).sum)

      assert(result == 10)
      assert(used.isInstanceOf[Long])
    }

    test("timeAndMemory returns a result, elapsed time, and memory usage") {
      val (result, elapsed, used) = timeAndMemory("abc".reverse)

      assert(result == "cba")
      assert(elapsed >= 0L)
      assert(used.isInstanceOf[Long])
    }
  }
end TimeAndMemoryTest
