package mckey_lib.geometry.math

import mckey_lib.geometry.grid.Pos
import utest.*

object PointTest extends TestSuite:
  private val Epsilon = 1e-9

  val tests = Tests {
    test("vector operations") {
      val first = Point(2.0, 3.0)
      val second = Point(-1.0, 4.0)

      assert(first + second == Point(1.0, 7.0))
      assert(first - second == Point(3.0, -1.0))
      assert(first * 2.0 == Point(4.0, 6.0))
      assert((first dot second) == 10.0)
      assert((first cross second) == 11.0)
    }

    test("length and normalization") {
      val point = Point(3.0, 4.0)

      assert((point.length - 5.0).abs < Epsilon)
      assert(point.normalized.exists(_ ~= Point(0.6, 0.8)))
      assert(Point.Zero.normalized.isEmpty)
    }

    test("sign returns component signs") {
      assert(Point(-3.5, 0.0).sign == Point(-1.0, 0.0))
      assert(Point(0.0, 7.2).sign == Point(0.0, 1.0))
    }

    test("~= supports default and explicit epsilon") {
      assert(Point(1.0, 2.0) ~= Point(1.0 + 1e-10, 2.0))
      assert(Point(1.0, 2.0).~=(Point(1.01, 2.0), 0.02))
    }

    test("Pos converts to Point without loss") {
      assert(Pos(-2, 7).toPoint == Point(-2.0, 7.0))
    }

    test("toPosOption accepts integral coordinates") {
      assert(Point(2.0, -3.0).toPosOption() == Some(Pos(2, -3)))
      assert(Point(2.0 + 1e-10, -3.0).toPosOption() == Some(Pos(2, -3)))
    }

    test("toPosOption rejects fractional, non-finite, and out-of-range coordinates") {
      assert(Point(2.1, 3.0).toPosOption().isEmpty)
      assert(Point(Double.NaN, 3.0).toPosOption().isEmpty)
      assert(Point(Int.MaxValue.toDouble + 1.0, 3.0).toPosOption().isEmpty)
    }

    test("roundToPos rounds to nearest integer") {
      assert(Point(2.6, -3.4).roundToPos == Pos(3, -3))
    }

    test("roundToPos rejects invalid coordinates") {
      assertThrows[IllegalArgumentException] {
        Point(Double.PositiveInfinity, 0.0).roundToPos
      }
      assertThrows[IllegalArgumentException] {
        Point(Int.MaxValue.toDouble + 1.0, 0.0).roundToPos
      }
    }
  }
end PointTest
