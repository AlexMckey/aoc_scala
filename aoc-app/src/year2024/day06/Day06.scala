package year2024.day06

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.{Dir, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.grid.CharGrid.given
import mckey_lib.grid.walker.Walker
import mckey_lib.ops.EitherOps.toRight

import scala.collection.mutable
import scala.collection.parallel.CollectionConverters.*

type Input = CharGrid

object Day06 extends Year2024Day[Input](6, "Guard Gallivant"):

  private case class PatrolResult(visited: Set[Pos], isLoop: Boolean)

  private val sampleInput =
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

  private def start(grid: Input): Walker =
    Walker.at(grid.posOf('^').get, Dir.N)

  private def nextState(grid: Input, walker: Walker): Walker =
    val forward = walker.step
    if grid.get(forward.pos).contains('#') then walker.turnRight else forward

  private def withObstacle(input: Input, obstacle: Pos): Input =
    input.updated(obstacle, '#')

  private def patrol(grid: Input): PatrolResult =
    val seen = mutable.Set.empty[Walker]
    var current = start(grid)

    while grid.contains(current.pos) && !seen(current) do
      seen += current
      current = nextState(grid, current)

    PatrolResult(seen.iterator.map(_.pos).toSet, grid.contains(current.pos))

  override def part1(grid: Input): EResult =
    patrol(grid).visited.size.toRight

  override def part2(grid: Input): EResult =
    val base = patrol(grid)
    val obstacles = base.visited - start(grid).pos
    val loopCount = obstacles.par.count: obstacle =>
      patrol(withObstacle(grid, obstacle)).isLoop
    loopCount.toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      sampleInput,
      Some(41) -> Some(6)
    )
  )

  override val expected: ExpectedResult = Some(4580) -> Some(1480)

@main def run(): Unit = Day06.runStandalone

//Year 2024 Day 06: Guard Gallivant
//   === TEST: Sample ===
// [V] Part 1: 41
// [V] Part 2: 6
//
//=== Running on Real Data ===
//Year 2024 Day 06: Guard Gallivant
//     Parse : [ 6.12ms |  576,75KB ]
// [V] Part 1: [ 11.4ms |    1,33MB ] -> 4580
// [V] Part 2: [  1.06s |  216,44MB ] -> 1480
