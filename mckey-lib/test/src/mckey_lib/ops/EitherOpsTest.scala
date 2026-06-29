package mckey_lib.ops

import mckey_lib.ops.EitherOps.*
import utest.*

object EitherOpsTest extends TestSuite:
  val tests = Tests {
    test("Either.right creates Right with a fixed Left type") {
      val result: Either[String, Int] = Either.right[String](42)

      assert(result == Right(42))
    }

    test("Either.when selects Right or Left by condition") {
      assert(Either.when(true)("ok")("bad") == Right("ok"))
      assert(Either.when(false)("ok")("bad") == Left("bad"))
    }

    test("toRight wraps a value in Right") {
      val result: Either[String, Int] = 7.toRight

      assert(result == Right(7))
    }
  }
end EitherOpsTest
