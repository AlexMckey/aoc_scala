package mckey_lib.geometry.math

import utest.*

object RayTest extends TestSuite:
  private val Epsilon = 1e-9

  val tests = Tests {
    test("construction normalizes direction") {
      val ray = Ray.from(Point(1.0, 1.0), Point(3.0, 4.0)).get

      assert((ray.direction.length - 1.0).abs < Epsilon)
      assert(ray.pointAt(5.0) ~= Point(4.0, 5.0))
    }

    test("construction rejects zero direction") {
      assert(Ray.from(Point.Zero, Point.Zero).isEmpty)
      assert(Ray.through(Point(1.0, 1.0), Point(1.0, 1.0)).isEmpty)
    }

    test("contains respects ray direction") {
      val ray = Ray.from(Point.Zero, Point(1.0, 0.0)).get

      assert(ray.contains(Point(3.0, 0.0)))
      assert(!ray.contains(Point(-3.0, 0.0)))
      assert(!ray.contains(Point(3.0, 1.0)))
    }

    test("distance clamps projection to origin") {
      val ray = Ray.from(Point.Zero, Point(1.0, 0.0)).get

      assert((ray.distanceTo(Point(3.0, 4.0)) - 4.0).abs < Epsilon)
      assert((ray.distanceTo(Point(-3.0, 4.0)) - 5.0).abs < Epsilon)
    }

    test("toLine creates the infinite line containing the ray") {
      val ray = Ray.through(Point(1.0, 1.0), Point(3.0, 3.0)).get
      val line = ray.toLine

      assert(line.contains(Point(1.0, 1.0)))
      assert(line.contains(Point(-10.0, -10.0)))
    }
  }
end RayTest
