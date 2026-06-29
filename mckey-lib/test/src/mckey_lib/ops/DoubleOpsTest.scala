package mckey_lib.ops

import mckey_lib.ops.DoubleOps.*
import utest.*

object DoubleOpsTest extends TestSuite:
  val tests = Tests {
    test("~= compares Double values with the default epsilon") {
      assert(1.0 ~= (1.0 + 1e-10))
      assert(!(1.0 ~= (1.0 + 1e-6)))
    }

    test("~= compares Double values with a custom epsilon") {
      assert(1.0.~=(1.4, 0.5))
      assert(!1.0.~=(1.6, 0.5))
    }
  }
end DoubleOpsTest
