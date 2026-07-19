package year2024.day20

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.Dirs
import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.CharGrid
import mckey_lib.grid.CharGrid.given
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import mckey_lib.traverse.BFS
import year2024.Year2024Day

final case class RaceTrack(grid: CharGrid):
  private val start = grid.posOf('S').get
  private val end = grid.posOf('E').get
  private val neighbors = grid.near(Dirs.Axis)((g, _, next) => g(next) != '#')
  private lazy val path =
    BFS(start, neighbors).findPathWithCost(end).getOrElse(Nil)

  def cheatCount(acceptsDuration: Int => Boolean, minimumSaving: Int): Long =
    path.iterator
      .flatMap: (from, fromDistance) =>
        path.iterator.collect:
          case (to, toDistance)
              if acceptsDuration(from.manhattanDistance(to).toInt) &&
                toDistance - fromDistance - from.manhattanDistance(to) >= minimumSaving =>
            1L
      .sum

type Input = RaceTrack

given Parser[Input] = summon[Parser[CharGrid]].map(RaceTrack.apply)

object Day20 extends Year2024Day[Input](20, "Race Condition"):
  private val sample =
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

  override def part1(track: Input): EResult =
    track.cheatCount(_ == 2, minimumSaving = 100).toRight

  override def part2(track: Input): EResult =
    track.cheatCount(_ <= 20, minimumSaving = 100).toRight

  override val tests: List[TestCase] = List(
    TestCase("Official sample", sample, Some(0L) -> Some(0L))
  )

  override val expected: ExpectedResult = Some(1321L) -> Some(971737L)

@main def run(): Unit = Day20.runStandalone

//Year 2024 Day 20: Race Condition
//   === TEST: Official sample ===
// [V] Part 1: 0
// [V] Part 2: 0
//
//=== Running on Real Data ===
//Year 2024 Day 20: Race Condition
//     Parse : [ 9.90ms | 586.41KB ]
// [V] Part 1: [ 701.ms | 2.65MB ] -> 1321
// [V] Part 2: [ 778.ms | 15.69MB ] -> 971737
