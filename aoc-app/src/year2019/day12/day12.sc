import mckey_lib.aoc.*
import mckey_lib.grids.*
import mckey_lib.syntax.*

val s = "<x=-1, y=0, z=2>\n<x=2, y=-10, z=-7>\n<x=4, y=-8, z=8>\n<x=3, y=5, z=-1>"

val moons =
  Parse.ints.parse(s).toOption.get
    .grouped(3)
    .map { case List(x, y, z) => Pos3D(x, y, z) }
    .toList

val p1 = moons(1) - moons(0)
p1.sign
moons.allPairs
