import mckey_lib.parser.Parser
import mckey_lib.geometry.grid.Pos3D
import mckey_lib.collection.IterableOps.allPairs

val s = "<x=-1, y=0, z=2>\n<x=2, y=-10, z=-7>\n<x=4, y=-8, z=8>\n<x=3, y=5, z=-1>"

val r = """<x=(-?\d+), y=(-?\d+), z=(-?\d+)>""".r

given posP: Parser[Pos3D] = Parser.matchedAs[Pos3D](r)
given listP: Parser[List[Pos3D]] = Parser.lines

val Right(moons) = listP.parse(s)
val p1 = moons(1) - moons(0)
p1.sign
moons.allPairs
