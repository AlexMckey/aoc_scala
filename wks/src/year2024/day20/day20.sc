import mckey_lib.geometry.grid.Dirs
import mckey_lib.grid.CharGrid
import mckey_lib.traverse.BFS

val sample =
  """###############
    |#...#...#.....#
    |#.#.#.#.#.###.#
    |#S#...#.#.#...#
    |#######.#.#.###
    |#######.#.#...#
    |#######.#.###.#
    |###..E#...#...#
    |###.#######.###
    |#...###...#...#
    |#.#####.#.###.#
    |#.#...#.#.#...#
    |#.#.#.#.#.#.#.#
    |#...#...#...###
    |###############""".stripMargin

val grid = CharGrid.fromString(sample)
val start = grid.posOf('S').get
val end = grid.posOf('E').get
val neighbors = grid.near(Dirs.Axis)((g, _, next) => g(next) != '#')
val path = BFS(start, neighbors).findPathWithCost(end).get

def cheatSavings(maxDuration: Int): Map[Long, Int] =
  (for
    (from, fromDistance) <- path
    (to, toDistance) <- path
    duration = from.manhattanDistance(to)
    if duration > 0 && duration <= maxDuration
    saving = toDistance - fromDistance - duration
    if saving > 0
  yield saving).groupMapReduce(identity)(_ => 1)(_ + _)

assert(cheatSavings(2)(2L) == 14)
assert(cheatSavings(20)(50L) == 285)
