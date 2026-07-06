package year2024.day10

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.sumMap
import mckey_lib.geometry.grid.{Dirs, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.grid.CharGrid.given
import mckey_lib.ops.EitherOps.toRight

type Input = CharGrid

object Day10 extends Year2024Day[Input](10, "Hoof It"):

  private val sampleInput =
    """89010123
      |78121874
      |87430965
      |96549874
      |45678903
      |32019012
      |01329801
      |10456732""".stripMargin

  private def starts(grid: Input): Iterator[Pos] =
    grid.allPosOf('0')

  private def trails(grid: Input): Iterator[Vector[Pos]] =
    val neighbors = grid.near(Dirs.Axis)((g, from, to) => g(to) - g(from) == 1)
    starts(grid).map: start =>
      (0 until 9).foldLeft(Vector(start)): (positions, _) =>
        positions.flatMap(neighbors)

  override def part1(grid: Input): EResult =
    trails(grid).sumMap(_.toSet.size).toRight

  override def part2(grid: Input): EResult =
    trails(grid).sumMap(_.size).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      sampleInput,
      Some(36) -> Some(81)
    )
  )

  override val expected: ExpectedResult =
    Some(674) -> Some(1372)

@main def run(): Unit = Day10.runStandalone

//Year 2024 Day 10: Hoof It
//   === TEST: Sample ===
// [V] Part 1: 36
// [V] Part 2: 81
//
//=== Running on Real Data ===
//Year 2024 Day 10: Hoof It
//     Parse : [ 4.00ms |  581,64KB ]
// [V] Part 1: [ 86.1ms |    2,66MB ] -> 674
// [V] Part 2: [ 38.5ms |    2,59MB ] -> 1372
