import mckey_lib.geometry.grid.Dirs
import mckey_lib.grid.CharGrid
import mckey_lib.grid.CharGrid.given
import mckey_lib.parser.Parser

val sampleInput =
  """89010123
    |78121874
    |87430965
    |96549874
    |45678903
    |32019012
    |01329801
    |10456732""".stripMargin

val grid = summon[Parser[CharGrid]].parse(sampleInput).toOption.get
val starts = grid.allPosOf('0').toVector
val neighbors = grid.near(Dirs.Axis)((g, from, to) => g(to) - g(from) == 1)

val trails = starts.map: start =>
  (0 until 9).foldLeft(Vector(start)): (positions, _) =>
    positions.flatMap(neighbors)

val scores = trails.map(_.toSet.size)
val ratings = trails.map(_.size)

assert(scores.sum == 36)
assert(ratings.sum == 81)
