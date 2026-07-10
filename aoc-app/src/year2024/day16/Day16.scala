package year2024.day16

import mckey_lib.NeighborsWithCost
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.{Dir, Dirs, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.grid.CharGrid.given
import mckey_lib.grid.walker.Walker
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import mckey_lib.traverse.Dijkstra
import year2024.Year2024Day

final case class Maze(grid: CharGrid):
  private val start = Walker(grid.posOf('S').get, Dir.E)
  private val endPos = grid.posOf('E').get

  private def open(pos: Pos): Boolean = grid.get(pos).exists(_ != '#')

  private def neighbors(backward: Boolean): NeighborsWithCost[Walker] = walker =>
    val next = if backward then walker.stepBack else walker.step
    List(walker.turnLeft -> 1000, walker.turnRight -> 1000) ++
      Option.when(open(next.pos))(next -> 1)

  private lazy val result: (score: Int, bestTileCount: Int) =
    val fromStart = Dijkstra(start, neighbors(backward = false)).traverse
    val ends = Dirs.Axis.map(Walker(endPos, _))
    val bestScore = ends.flatMap(fromStart.get).min
    val toEnd = ends
      .map(end => Dijkstra(end, neighbors(backward = true)).traverse)
      .reduce: (left, right) =>
        left.keySet.union(right.keySet).iterator.map: state =>
          state -> math.min(left.getOrElse(state, Int.MaxValue), right.getOrElse(state, Int.MaxValue))
        .toMap
    val bestTiles = fromStart.iterator.collect:
      case (state, cost) if toEnd.get(state).exists(_ == bestScore - cost) => state.pos
    bestScore -> bestTiles.toSet.size

  def score: Int = result.score
  def bestTileCount: Int = result.bestTileCount

type Input = Maze

given Parser[Input] = summon[Parser[CharGrid]].map(Maze.apply)

object Day16 extends Year2024Day[Input](16, "Reindeer Maze"):
  private val sample1 =
    """###############
      |#.......#....E#
      |#.#.###.#.###.#
      |#.....#.#...#.#
      |#.###.#####.#.#
      |#.#.#.......#.#
      |#.#.#####.###.#
      |#...........#.#
      |###.#.#####.#.#
      |#...#.....#.#.#
      |#.#.#.###.#.#.#
      |#.....#...#.#.#
      |#.###.#.#.#.#.#
      |#S..#.....#...#
      |###############""".stripMargin

  private val sample2 =
    """#################
      |#...#...#...#..E#
      |#.#.#.#.#.#.#.#.#
      |#.#.#.#...#...#.#
      |#.#.#.#.###.#.#.#
      |#...#.#.#.....#.#
      |#.#.#.#.#.#####.#
      |#.#...#.#.#.....#
      |#.#.#####.#.###.#
      |#.#.#.......#...#
      |#.#.###.#####.###
      |#.#.#...#.....#.#
      |#.#.#.#####.###.#
      |#.#.#.........#.#
      |#.#.#.#########.#
      |#S#.............#
      |#################""".stripMargin

  override def part1(maze: Input): EResult = maze.score.toRight
  override def part2(maze: Input): EResult = maze.bestTileCount.toRight

  override val tests: List[TestCase] = List(
    TestCase("Official sample 1", sample1, Some(7036) -> Some(45)),
    TestCase("Official sample 2", sample2, Some(11048) -> Some(64))
  )

  override val expected: ExpectedResult = Some(90440) -> Some(479)

@main def run(): Unit = Day16.runStandalone

//Year 2024 Day 16: Reindeer Maze
//   === TEST: Official sample 1 ===
// [V] Part 1: 7036
// [V] Part 2: 45
//   === TEST: Official sample 2 ===
// [V] Part 1: 11048
// [V] Part 2: 64
//
//=== Running on Real Data ===
//Year 2024 Day 16: Reindeer Maze
//     Parse : [ 7.77ms | 627,81KB ]
// [V] Part 1: [ 938.ms | 66,67MB ] -> 90440
// [V] Part 2: [ 1.48ms | 1,80MB ] -> 479
