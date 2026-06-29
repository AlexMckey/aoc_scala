package mckey_lib.ops

import mckey_lib.ops.LoopOps.*
import utest.*

object LoopOpsTest extends TestSuite:
  val tests = Tests {
    test("Int.repeated applies a function n times") {
      assert(5.repeated(1)(_ * 2) == 32)
      assert(0.repeated("x")(_ + "!") == "x")
      assert((-1).repeated("x")(_ + "!") == "x")
    }

    test("LoopOps.repeated returns a reusable function") {
      val addThreeTimes = repeated[Int](_ + 2, 3)

      assert(addThreeTimes(1) == 7)
    }
  }
end LoopOpsTest
