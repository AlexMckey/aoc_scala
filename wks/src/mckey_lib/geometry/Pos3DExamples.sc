import mckey_lib.geometry.grid.*

val pos3DExamples = {
  println("=== 3D positions and directions ===")

  val origin = Pos3D.Zero
  val point = Pos3D(2, -3, 5)
  val target = Pos3D(-4, -3, 9)
  val direction = Dir3D.between(point, target)

  println(s"Normalized direction: ${direction.underlying}")
  println(s"Direction components: ${direction.simplify.map(_.underlying)}")
  println(s"Move forward three times: ${origin.toDir(Dir3D.F, 3)}")
  println(s"Axis neighbors: ${origin.nearAxis}")
  println(s"Number of all adjacent neighbors: ${origin.nearAll.size}")
  println(s"Manhattan distance: ${point |-|(target)}")
  println(s"Squared Euclidean distance: ${point <-> target}")
  println(s"Cross product with x axis: ${point cross Pos3D(1, 0, 0)}")

  println("\n=== Scanner-style orientations ===")

  val beacon = Pos3D(1, 2, 3)
  val orientations = beacon.rotations

  println(s"Roll: ${beacon.roll}")
  println(s"Turn: ${beacon.turn}")
  println(s"Orientation count: ${orientations.size}")
  println(s"Unique orientation count: ${orientations.distinct.size}")
  println(s"First eight orientations: ${orientations.take(8)}")
}
