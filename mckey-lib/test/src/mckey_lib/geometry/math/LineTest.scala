package mckey_lib.geometry.math

import mckey_lib.geometry.Intersection
import utest.*

object LineTest extends TestSuite:
  private val Epsilon = 1e-9

  val tests = Tests {
    test("through creates a line through two distinct points") {
      val line = Line.through(Point(0.0, 1.0), Point(2.0, 5.0)).get

      assert(line.contains(Point(0.0, 1.0)))
      assert(line.contains(Point(2.0, 5.0)))
      assert(line.slope.exists(slope => (slope - 2.0).abs < Epsilon))
    }

    test("through rejects identical points") {
      assert(Line.through(Point(1.0, 1.0), Point(1.0, 1.0)).isEmpty)
    }

    test("horizontal and vertical lines") {
      val horizontal = Line.horizontal(2.0)
      val vertical = Line.vertical(3.0)

      assert(horizontal.isHorizontal)
      assert(!horizontal.isVertical)
      assert(vertical.isVertical)
      assert(!vertical.isHorizontal)
      assert(horizontal.yAt(100.0) == Some(2.0))
      assert(vertical.xAt(-100.0) == Some(3.0))
    }

    test("distance and closest point") {
      val line = Line.horizontal(2.0)

      assert((line.distanceTo(Point(5.0, 7.0)) - 5.0).abs < Epsilon)
      assert(line.closestPointTo(Point(5.0, 7.0)) ~= Point(5.0, 2.0))
    }

    test("intersection distinguishes point, parallel, and coincident lines") {
      val horizontal = Line.horizontal(2.0)
      val vertical = Line.vertical(3.0)

      assert(
        horizontal.intersect(vertical) ==
          Intersection.At(Point(3.0, 2.0))
      )
      assert(
        horizontal.intersect(Line.horizontal(5.0)) ==
          Intersection.Disjoint
      )
      assert(
        horizontal.intersect(Line.fromCoefficients(0.0, 2.0, -4.0).get) ==
          Intersection.Overlap(horizontal)
      )
    }

    test("parallel and perpendicular lines through a point") {
      val line = Line.fromSlopeIntercept(1.0, 0.0)
      val point = Point(2.0, 3.0)
      val parallel = line.parallelThrough(point)
      val perpendicular = line.perpendicularThrough(point)

      assert(parallel.contains(point))
      assert(perpendicular.contains(point))
      assert(line.isParallelTo(parallel))
      assert(line.isPerpendicularTo(perpendicular))
    }
  }
end LineTest
