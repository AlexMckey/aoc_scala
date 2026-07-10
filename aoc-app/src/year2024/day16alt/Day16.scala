package year2024.day16alt

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.{Dir, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.grid.CharGrid.given
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2024.Year2024Day

import scala.collection.mutable

final case class Reindeer(score: Int, pos: Pos, dir: Dir, path: List[Pos]):
  def neighbors: List[Reindeer] = List(
    Reindeer(score + 1, pos + dir, dir, path :+ (pos + dir)),
    Reindeer(score + 1000, pos, dir.rotL, path),
    Reindeer(score + 1000, pos, dir.rotR, path)
  )

final case class Maze(grid: CharGrid):
  private val startPos = grid.posOf('S').get
  private val endPos = grid.posOf('E').get

  lazy val solve: (Int, Set[Pos]) =
    val start = Reindeer(0, startPos, Dir.E, List(startPos))
    val visited = mutable.Map.empty[(Pos, Dir), Int]
    val queue = mutable.PriorityQueue(start)(using Ordering.by(-_.score))
    var bestScore = Int.MaxValue
    val bestTiles = mutable.Set.empty[Pos]

    while queue.headOption.exists(_.score <= bestScore) do
      val reindeer = queue.dequeue()
      if reindeer.pos == endPos then
        bestScore = reindeer.score
        bestTiles.addAll(reindeer.path)
      else if visited.get(reindeer.pos -> reindeer.dir).forall(reindeer.score <= _) then
        visited(reindeer.pos -> reindeer.dir) = reindeer.score
        queue.addAll(reindeer.neighbors.filter(next => grid.get(next.pos).exists(_ != '#')))

    bestScore -> bestTiles.toSet

type Input = Maze

given Parser[Input] = summon[Parser[CharGrid]].map(Maze.apply)

object Day16 extends Year2024Day[Input](16, "Reindeer Maze", "paths"):
  private val sample =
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

  override def part1(maze: Input): EResult = maze.solve._1.toRight
  override def part2(maze: Input): EResult = maze.solve._2.size.toRight

  override val tests: List[TestCase] = List(
    TestCase("Official sample", sample, Some(7036) -> Some(45))
  )

  override val expected: ExpectedResult = Some(90440) -> Some(479)

@main def run(): Unit = Day16.runStandalone

//Year 2024 Day 16 paths: Reindeer Maze
//   === TEST: Official sample ===
// [V] Part 1: 7036
// [V] Part 2: 45
//
//=== Running on Real Data ===
//Year 2024 Day 16 paths: Reindeer Maze
//     Parse : [ 14.7ms | 384,92KB ]
// [V] Part 1: [ 1.17s | 207,12MB ] -> 90440
// [V] Part 2: [ 0.70ms | 1024,00KB ] -> 479
