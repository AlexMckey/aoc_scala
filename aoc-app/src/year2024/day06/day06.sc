import mckey_lib.geometry.grid.Dir
import mckey_lib.grid.CharGrid
import mckey_lib.grid.walker.Walker

import scala.collection.mutable

val sampleInput =
  """....#.....
    |.........#
    |..........
    |..#.......
    |.......#..
    |..........
    |.#..^.....
    |........#.
    |#.........
    |......#...""".stripMargin

val grid = CharGrid.fromString(sampleInput)

case class PatrolResult(visited: Set[mckey_lib.geometry.grid.Pos], isLoop: Boolean)

def nextState(grid: CharGrid, walker: Walker): Walker =
  val forward = walker.step
  if grid.get(forward.pos).contains('#') then walker.turnRight else forward

def patrol(grid: CharGrid): PatrolResult =
  val seen = mutable.Set.empty[Walker]
  var current = Walker.at(grid.posOf('^').get, Dir.N)

  while grid.contains(current.pos) && !seen(current) do
    seen += current
    current = nextState(grid, current)

  PatrolResult(seen.iterator.map(_.pos).toSet, grid.contains(current.pos))

val samplePatrol = patrol(grid)
val samplePart1 = samplePatrol.visited.size
val sampleStart = grid.posOf('^').get
val samplePart2 =
  (samplePatrol.visited - sampleStart)
    .count(pos => patrol(grid.updated(pos, '#')).isLoop)
