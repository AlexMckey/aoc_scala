package mckey_lib.ops

import mckey_lib.ops.StringOps.*
import utest.*

object StringOpsTest extends TestSuite:
  val tests = Tests {
    test("asBlocks / asStrs / asWords") {
      assert("a\n\nb\n\n".asBlocks == Vector("a", "b"))
      assert("a\r\n\r\nb\r\n\r\n".asBlocks == Vector("a", "b"))
      assert("a\r\rb".asBlocks == Vector("a", "b"))
      assert("a\n\nb\n".asStrs == Vector("a", "b"))
      assert("a  b c".asWords() == Vector("a", "b", "c"))
      assert("a,b,,c".asWords(",") == Vector("a", "b", "c"))
    }

    test("asInts / asLongs") {
      assert("1\n2\n\n3".asInts() == Vector(1, 2, 3))
      assert("1,2,,3".asLongs(",") == Vector(1L, 2L, 3L))
    }

    test("radix and indices") {
      assert("ff".toIntRadix(16) == 255)
      assert("1010".toLongRadix(2) == 10L)
      assert("banana".indicesOf('a') == Vector(1, 3, 5))
    }

    test("slicesFrom splits at supplied start positions") {
      assert("abcdefgh".slicesFrom(List(0, 3, 5)) == Vector("abc", "de", "fgh"))
      assert("abcd".slicesFrom(Array(0, 4)) == Vector("abcd", ""))
    }

    test("slicesFrom validates positions") {
      assertThrows[IllegalArgumentException]("abc".slicesFrom(Nil))
      assertThrows[IllegalArgumentException]("abc".slicesFrom(List(1)))
      assertThrows[IllegalArgumentException]("abc".slicesFrom(List(0, 2, 2)))
      assertThrows[IllegalArgumentException]("abc".slicesFrom(List(0, 4)))
    }

    test("extractors I / L / C / LR") {
      val parsedInt = "42" match { case I(v) => Some(v); case _ => None }
      val parsedLong = "1234567890123" match { case L(v) => Some(v); case _ => None }
      val parsedChar = "x" match { case C(v) => Some(v); case _ => None }
      val parsedRange = "3-5" match { case LR(r) => Some(r.toVector); case _ => None }

      assert(parsedInt == Some(42))
      assert(parsedLong == Some(1234567890123L))
      assert(parsedChar == Some('x'))
      assert(parsedRange == Some(Vector(3L, 4L, 5L)))
    }

    test("leftPad / hex2bin / bin2dec") {
      assert(leftPad(4, "7") == "0007")
      assert(leftPad(4, "7", 'x') == "xxx7")
      assert(hex2bin('f') == "1111")
      assert(hex2bin("0f") == "00001111")
      assert(bin2dec("1010") == 10L)
      assertThrows[NumberFormatException](bin2dec("1".repeat(64)))
    }
  }
end StringOpsTest
