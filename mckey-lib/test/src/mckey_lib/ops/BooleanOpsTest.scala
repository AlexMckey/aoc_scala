package mckey_lib.ops

import mckey_lib.ops.BooleanOps.*
import utest.*

object BooleanOpsTest extends TestSuite:
  val tests = Tests {
    test("option / noption return Some when their condition holds") {
      assert(true.option(42) == Some(42))
      assert(false.option(42).isEmpty)
      assert(false.noption(42) == Some(42))
      assert(true.noption(42).isEmpty)
    }

    test("flatOption evaluates Option only for true") {
      var evaluated = false
      val result = false.flatOption {
        evaluated = true
        Some(1)
      }

      assert(result.isEmpty)
      assert(!evaluated)
      assert(true.flatOption(Some(7)) == Some(7))
    }

    test("either returns Right for true and Left for false") {
      assert(true.either("right", "left") == Right("right"))
      assert(false.either("right", "left") == Left("left"))
    }
  }
end BooleanOpsTest
