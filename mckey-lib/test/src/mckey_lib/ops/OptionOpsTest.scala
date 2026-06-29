package mckey_lib.ops

import mckey_lib.ops.OptionOps.*
import utest.*

object OptionOpsTest extends TestSuite:
  val tests = Tests {
    test("strengthL / strengthR / as") {
      assert(Some(2).strengthL("x") == Some("x" -> 2))
      assert(Some(2).strengthR("x") == Some(2 -> "x"))
      assert(Some(2).as("x") == Some("x"))
      assert(Option.empty[Int].as("x").isEmpty)
    }

    test("| / || / cata") {
      assert((Some(2) | 5) == 2)
      assert((Option.empty[Int] | 5) == 5)
      assert((Option.empty[Int] || Some(7)) == Some(7))
      assert(Some(3).cata(_ * 2, 0) == 6)
      assert(Option.empty[Int].cata(_ * 2, 0) == 0)
    }

    test("when / - / some") {
      assert(Some(3).when(true) == Some(3))
      assert(Some(3).when(false).isEmpty)
      assert((Some(3) - 3).isEmpty)
      assert((Some(3) - 4) == Some(3))
      assert(9.some == Some(9))
    }
  }
end OptionOpsTest
