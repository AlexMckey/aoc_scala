package mckey_lib.geometry.grid

import mckey_lib.geometry.Intersection
import mckey_lib.geometry.math.Point
import utest.*

object SegmentTest extends TestSuite:
  val tests = Tests {
    test("contains checks exact lattice geometry") {
      val line = Segment(Pos(0, 0), Pos(6, 4))

      assert(line.contains(Pos(3, 2)))
      assert(!line.contains(Pos(1, 1)))
      assert(!line.contains(Pos(9, 6)))
    }

    test("contains does not overflow at Int boundaries") {
      val line = Segment(Pos(Int.MinValue, Int.MinValue), Pos(Int.MaxValue, Int.MaxValue))

      assert(line.contains(Pos.Zero))
      assert(!line.contains(Pos(0, 1)))
    }

    test("latticePoints and rasterPoints have distinct meanings") {
      val line = Segment(Pos(0, 0), Pos(6, 4))

      assert(line.latticePoints.toList == List(Pos(0, 0), Pos(3, 2), Pos(6, 4)))
      assert(
        line.rasterPoints.toList ==
          List(Pos(0, 0), Pos(1, 1), Pos(2, 1), Pos(3, 2), Pos(4, 3), Pos(5, 3), Pos(6, 4))
      )
    }

    test("zero segment has one lattice and raster point") {
      val line = Segment(Pos(2, 3), Pos(2, 3))

      assert(line.latticeSteps == 0)
      assert(line.latticePoints.toList == List(Pos(2, 3)))
      assert(line.rasterPoints.toList == List(Pos(2, 3)))
    }

    test("length returns Euclidean length") {
      assert(Segment(Pos(0, 0), Pos(3, 4)).length == 5.0)
    }

    test("midpoint exposes exact Point and optional Pos") {
      assert(Segment(Pos(0, 0), Pos(4, 2)).midpoint == Point(2.0, 1.0))
      assert(Segment(Pos(0, 0), Pos(4, 2)).midpointPos == Some(Pos(2, 1)))
      assert(Segment(Pos(0, 0), Pos(3, 2)).midpointPos.isEmpty)
    }

    test("conversion to math Segment is lossless") {
      assert(
        Segment(Pos(-1, 2), Pos(3, 4)).toMathSegment ==
          mckey_lib.geometry.math.Segment(Point(-1.0, 2.0), Point(3.0, 4.0))
      )
    }

    test("intersection returns an integral crossing") {
      val first = Segment(Pos(0, 0), Pos(4, 4))
      val second = Segment(Pos(0, 4), Pos(4, 0))

      assert(first.intersect(second) == Intersection.At(Pos(2, 2)))
    }

    test("intersection rejects a non-integral crossing") {
      val first = Segment(Pos(0, 0), Pos(1, 1))
      val second = Segment(Pos(0, 1), Pos(1, 0))

      assert(first.intersect(second) == Intersection.Disjoint)
    }

    test("intersection reports overlapping segment") {
      val first = Segment(Pos(0, 0), Pos(6, 0))
      val second = Segment(Pos(2, 0), Pos(8, 0))

      assert(
        first.intersect(second) ==
          Intersection.Overlap(Segment(Pos(2, 0), Pos(6, 0)))
      )
    }

    test("collection helpers") {
      val lines = List(
        Segment(Pos(-2, 5), Pos(3, 1)),
        Segment(Pos(0, -4), Pos(7, 2))
      )

      val box = lines.boundingBox match
        case nonEmpty: Box.NonEmpty => nonEmpty
        case Box.Empty              => throw new Exception("Expected a non-empty box")

      assert(box.bl == Pos(-2, -4))
      assert(box.ur == Pos(7, 5))
      assert(lines.totalLength > 0.0)
    }
  }
end SegmentTest
