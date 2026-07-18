package year2024.day20alt

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.{Dirs, Pos}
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
  private lazy val fromStart = BFS(start, neighbors).traverse
  private lazy val toEnd = BFS(end, neighbors).traverse
  private lazy val normalDuration = fromStart(end)

  private def cheatOffsets(maxDuration: Int): Vector[(Pos, Int)] =
    (for
      dx <- -maxDuration to maxDuration
      dy <- -maxDuration to maxDuration
      duration = math.abs(dx) + math.abs(dy)
      if duration > 0 && duration <= maxDuration
    yield Pos(dx, dy) -> duration).toVector

  def cheatCount(maxDuration: Int, minimumSaving: Int): Long =
    val offsets = cheatOffsets(maxDuration)
    fromStart.iterator.map: (from, fromDistance) =>
      offsets.count: (offset, duration) =>
        toEnd.get(from + offset).exists: toDistance =>
          normalDuration - (fromDistance + duration + toDistance) >= minimumSaving
    .sum

type Input = RaceTrack

given Parser[Input] = summon[Parser[CharGrid]].map(RaceTrack.apply)

object Day20 extends Year2024Day[Input](20, "Race Condition", "dual-bfs"):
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
    track.cheatCount(maxDuration = 2, minimumSaving = 100).toRight

  override def part2(track: Input): EResult =
    track.cheatCount(maxDuration = 20, minimumSaving = 100).toRight

  override val tests: List[TestCase] = List(
    TestCase("Official sample", sample, Some(0L) -> Some(0L))
  )

  override val expected: ExpectedResult = Some(1321L) -> Some(971737L)

@main def run(): Unit = Day20.runStandalone

//Year 2024 Day 20 dual-bfs: Race Condition
//   === TEST: Official sample ===
// [V] Part 1: 0
// [V] Part 2: 0
//
//=== Running on Real Data ===
//Year 2024 Day 20 dual-bfs: Race Condition
//     Parse : [ 6.73ms | 621.23KB ]
// [V] Part 1: [ 93.6ms | 3.44MB ] -> 1321
// [V] Part 2: [ 409.ms | 72.05MB ] -> 971737
