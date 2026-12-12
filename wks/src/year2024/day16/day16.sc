import mckey_lib.grids.*

val sample =
  """#####
    |#S.E#
    |#####""".stripMargin

val grid = CharGrid.fromString(sample)
val start = Walker(grid.posOf('S').get, Dir.E)

assert(start.step.pos == grid.posOf('.').get)
assert(start.turnLeft.dir == Dir.N)
assert(grid.get(start.step.pos).exists(_ != '#'))
