package mckey_lib.rational

import utest.*

object RationalTest extends TestSuite:
  val tests = Tests {
    test("apply - reduces fractions and keeps denominator positive") {
      assert(Rational(200, 400).toString == "1/2")
      assert(Rational(-2, -4).toString == "1/2")
      assert(Rational(2, -4).toString == "-1/2")
      assert(Rational(0, -7).toString == "0")
    }

    test("apply - rejects zero denominator") {
      assertThrows[IllegalArgumentException] {
        Rational(1, 0)
      }
    }

    test("Long syntax creates rational values") {
      assert((1 \ 3).toString == "1/3")
      assert(5.toRational.toString == "5")
    }

    test("arithmetic - plus minus times div") {
      val left = 1 \ 3
      val right = 2 \ 5

      assert(Rational.plus(left, right).toString == "11/15")
      assert(Rational.minus(left, right).toString == "-1/15")
      assert(Rational.times(left, right).toString == "2/15")
      assert(Rational.div(left, right).toString == "5/6")
    }

    test("arithmetic with BigInt and Long operands") {
      val rational = 2 \ 3

      assert((rational * BigInt(6)).toString == "4")
      assert((rational / BigInt(2)).toString == "1/3")
      assert((3L * rational).toString == "2")
      assert((3L / rational).toString == "9/2")
    }

    test("div - rejects division by zero rational") {
      assertThrows[IllegalArgumentException] {
        Rational.div(1 \ 2, Rational(0))
      }

      assertThrows[IllegalArgumentException] {
        3L / Rational(0)
      }
    }

    test("parseString parses integers, fractions, spaces, and signs") {
      assert(Rational.parseString("42") == Some(Rational(42)))
      assert(Rational.parseString(" 6 / -8 ") == Some(-3 \ 4))
      assert(Rational.parseString("bad").isEmpty)
      assert(Rational.parseString("1/0").isEmpty)
      assert(Rational.parseString("1/2/3").isEmpty)
    }

    test("String.toRational returns parsed value or throws NumberFormatException") {
      assert("10/25".toRational == (2 \ 5))

      assertThrows[NumberFormatException] {
        "not-a-rational".toRational
      }

      assertThrows[NumberFormatException] {
        "1/0".toRational
      }
    }

    test("ordering compares by rational value") {
      val values = List(3 \ 4, 1 \ 2, -1 \ 3, 2 \ 3)

      assert(values.sorted == List(-1 \ 3, 1 \ 2, 2 \ 3, 3 \ 4))
      assert(Rational.compare(2 \ 4, 1 \ 2) == 0)
    }

    test("conversions follow Fractional truncation behavior") {
      val value = 7 \ 3

      assert(Rational.toLong(value) == 2L)
      assert(Rational.toInt(value) == 2)
      assert(Rational.toDouble(value) == 7.0 / 3.0)
      assert(Rational.toFloat(value) == (7.0 / 3.0).toFloat)
    }

    test("integral conversions use BigInt narrowing outside primitive ranges") {
      assert(Rational.toLong(Rational(BigInt(Long.MaxValue) + 1, BigInt(1))) == Long.MinValue)
      assert(Rational.toInt(Rational(BigInt(Int.MaxValue) + 1, BigInt(1))) == Int.MinValue)
    }

    test("abs and negate keep values normalized") {
      val value = -2 \ 3

      assert(Rational.abs(value) == (2 \ 3))
      assert(Rational.negate(value) == (2 \ 3))
    }

    test("BigInt arithmetic does not overflow Long") {
      val extreme = Rational(BigInt("9999999999999999999999"), BigInt(1))
      val squared = Rational.times(extreme, extreme)

      assert(squared.toString == "99999999999999999999980000000000000000000001")
    }
  }
end RationalTest
