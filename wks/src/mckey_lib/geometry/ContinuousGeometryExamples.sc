import mckey_lib.geometry.Intersection
import mckey_lib.geometry.math.*
import mckey_lib.geometry.grid.Pos

val continuousGeometryExamples = {
  println("=== Points and safe construction ===")

  val vector = Point(3.0, 4.0)
  println(s"Length: ${vector.length}")
  println(s"Normalized: ${vector.normalized}")
  println(s"Zero vector normalization: ${Point.Zero.normalized}")
  println(s"Integral conversion: ${Point(2.0, -3.0).toPosOption()}")
  println(s"Non-integral conversion: ${Point(2.25, -3.0).toPosOption()}")
  println(s"Grid position as point: ${Pos(5, 7).toPoint}")

  println("\n=== Lines ===")

  val diagonal = Line.unsafeThrough(Point(0, 0), Point(4, 4))
  val vertical = Line.vertical(2)
  val parallel = diagonal.parallelThrough(Point(0, 1))
  val perpendicular = diagonal.perpendicularThrough(Point(2, 2))

  println(s"Identical points define a line: ${Line.through(Point(1, 1), Point(1, 1))}")
  println(s"Diagonal and vertical: ${diagonal.intersect(vertical)}")
  println(s"Parallel lines: ${diagonal.intersect(parallel)}")
  println(s"Coincident lines: ${diagonal.intersect(diagonal)}")
  println(s"Perpendicular check: ${diagonal.isPerpendicularTo(perpendicular)}")
  println(s"Closest point to (3,0): ${diagonal.closestPointTo(Point(3, 0))}")

  println("\n=== Rays and segments ===")

  val ray = Ray.unsafe(Point.Zero, Point(2, 0))
  val crossing = Segment(Point(0, 0), Point(4, 4))
  val other = Segment(Point(0, 4), Point(4, 0))
  val overlap = Segment(Point(2, 2), Point(6, 6))
  val disjoint = Segment(Point(0, 5), Point(4, 5))

  println(s"Point at ray parameter 3: ${ray.pointAt(3)}")
  println(s"Ray contains a forward point: ${ray.contains(Point(5, 0))}")
  println(s"Ray contains a point behind origin: ${ray.contains(Point(-1, 0))}")
  println(s"Closest point on ray: ${ray.closestPointTo(Point(-2, 3))}")
  println(s"Closest point on segment: ${crossing.closestPointTo(Point(4, 0))}")
  println(s"Single-point intersection: ${crossing.intersect(other)}")
  println(s"Overlapping intersection: ${crossing.intersect(overlap)}")
  println(s"Disjoint intersection: ${crossing.intersect(disjoint)}")

  crossing.intersect(overlap) match
    case Intersection.At(point) => println(s"Intersection point: $point")
    case Intersection.Overlap(segment) => println(s"Overlap segment: $segment")
    case Intersection.Disjoint => println("No intersection")

  val almostIntegral = Point(2.0 + 1e-10, 3.0 - 1e-10)
  println(s"Default epsilon comparison: ${almostIntegral ~= Point(2, 3)}")
  println(s"Default epsilon conversion: ${almostIntegral.toPosOption()}")
}
