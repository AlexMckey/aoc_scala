package mckey_lib.geometry.math

import mckey_lib.geometry.Intersection
import utest.*

object SegmentTest extends TestSuite:
  private val Epsilon = 1e-9

  val tests = Tests {
    test("basic geometry") {
      val segment = Segment(Point(0.0, 0.0), Point(3.0, 4.0))

      assert((segment.length - 5.0).abs < Epsilon)
      assert(segment.midpoint == Point(1.5, 2.0))
      assert(segment.contains(Point(1.5, 2.0)))
      assert(!segment.contains(Point(3.0, 3.0)))
    }

    test("distance clamps projection to the segment") {
      val segment = Segment(Point(0.0, 0.0), Point(4.0, 0.0))

      assert((segment.distanceTo(Point(2.0, 3.0)) - 3.0).abs < Epsilon)
      assert((segment.distanceTo(Point(7.0, 0.0)) - 3.0).abs < Epsilon)
    }

    test("zero segment behaves as a point") {
      val segment = Segment(Point(2.0, 3.0), Point(2.0, 3.0))

      assert(segment.isPoint)
      assert(segment.toLine.isEmpty)
      assert(segment.contains(Point(2.0, 3.0)))
      assert((segment.distanceTo(Point(5.0, 7.0)) - 5.0).abs < Epsilon)
    }

    test("intersection finds crossing point") {
      val first = Segment(Point(0.0, 0.0), Point(4.0, 4.0))
      val second = Segment(Point(0.0, 4.0), Point(4.0, 0.0))

      assert(
        first.intersect(second) ==
          Intersection.At(Point(2.0, 2.0))
      )
    }

    test("intersection reports overlap") {
      val first = Segment(Point(0.0, 0.0), Point(6.0, 0.0))
      val second = Segment(Point(2.0, 0.0), Point(8.0, 0.0))

      assert(
        first.intersect(second) ==
          Intersection.Overlap(
            Segment(Point(2.0, 0.0), Point(6.0, 0.0))
          )
      )
    }

    test("intersection handles point segments") {
      val point = Segment(Point(2.0, 0.0), Point(2.0, 0.0))
      val segment = Segment(Point(0.0, 0.0), Point(4.0, 0.0))

      assert(point.intersect(segment) == Intersection.At(Point(2.0, 0.0)))
    }

    test("intersect with Line distinguishes crossing, overlap, and disjoint") {
      val segment = Segment(Point(0.0, 0.0), Point(4.0, 0.0))

      assert(
        segment.intersect(Line.vertical(2.0)) ==
          Intersection.At(Point(2.0, 0.0))
      )
      assert(
        segment.intersect(Line.horizontal(0.0)) ==
          Intersection.Overlap(segment)
      )
      assert(
        segment.intersect(Line.vertical(8.0)) ==
          Intersection.Disjoint
      )
    }
  }
end SegmentTest
