import mckey_lib.geometry.grid.Dir
import mckey_lib.grid.CharGrid
import mckey_lib.grid.walker.Walker

val sample =
  """#####
    |#S.E#
    |#####""".stripMargin

val grid = CharGrid.fromString(sample)
val start = Walker(grid.posOf('S').get, Dir.E)

assert(start.step.pos == grid.posOf('.').get)
assert(start.turnLeft.dir == Dir.N)
assert(grid.get(start.step.pos).exists(_ != '#'))
