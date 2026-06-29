import mckey_lib.geometry.Intersection
import mckey_lib.geometry.grid.*

val gridGeometryExamples = {
  println("=== Positions and directions ===")

  val start = Pos(2, 3)
  val target = Pos(7, 1)
  val direction = Dir.between(start, target)

  println(s"Direction from $start to $target: ${direction.underlying}")
  println(s"Move east twice: ${start.toDir(Dir.E, 2)}")
  println(s"North rotated right: ${Dir.N.rotR.underlying}")
  println(s"North-east simplified: ${Dir.NE.simplify.map(_.underlying)}")
  println(s"Grid north in mathematical coordinates: ${Dir.N.gridToMath.underlying}")
  println(s"Axis neighbors: ${start.nearAxis}")
  println(s"All eight neighbors: ${start.nearAll}")

  println("\n=== Exact lattice lines and raster lines ===")

  val lineStart = Pos(0, 0)
  val lineEnd = Pos(6, 4)

  println(s"Lattice points: ${Pos.latticeLine(lineStart, lineEnd).toList}")
  println(s"Bresenham raster: ${Pos.bresenhamLine(lineStart, lineEnd).toList}")

  println("\n=== Inclusive boxes ===")

  val box = Box.normalized(Pos(4, 3), Pos(1, 1))
  val other = Box.normalized(Pos(3, 2), Pos(6, 4))
  val bounding = Box.bounding(List(Pos(-2, 5), Pos(3, 1), Pos(0, 8)))

  println(s"Normalized box: $box")
  println(s"Dimensions and area: ${box.dimensions}, ${box.area}")
  println(s"Contains (4,3): ${box.contains(Pos(4, 3))}")
  println(s"Intersection: ${box.intersect(other)}")
  println(s"Enclosing union: ${box.union(other)}")
  println(s"Bounding box: $bounding")
  println(s"Empty bounding box: ${Box.bounding(Nil)}")

  println("\n=== Integer segments ===")

  val diagonal = Segment(Pos(0, 0), Pos(6, 4))
  val crossing = Segment(Pos(0, 4), Pos(6, 0))
  val overlapping = Segment(Pos(3, 2), Pos(9, 6))

  println(s"Exact lattice points: ${diagonal.latticePoints.toList}")
  println(s"Rasterized points: ${diagonal.rasterPoints.toList}")
  println(s"Lattice steps: ${diagonal.latticeSteps}")
  println(s"Midpoint as Pos: ${diagonal.midpointPos}")
  println(s"Crossing intersection: ${diagonal.intersect(crossing)}")
  println(s"Overlap intersection: ${diagonal.intersect(overlapping)}")

  diagonal.intersect(crossing) match
    case Intersection.At(point) => println(s"The segments cross at $point")
    case Intersection.Overlap(segment) => println(s"The segments overlap along $segment")
    case Intersection.Disjoint => println("The segments are disjoint")
}
