package year2024.day04

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.{Dir, Dirs, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.grid.CharGrid.given
import mckey_lib.ops.EitherOps.toRight

type Input = CharGrid

object Day04 extends Year2024Day[Input](4, "Ceres Search"):

  private val sampleInput =
    """MMMSXXMASM
      |MSAMXMSMSA
      |AMXSXMAAMM
      |MSAMASMSMX
      |XMASAMXAMM
      |XXAMMXXAMA
      |SMSMSASXSS
      |SAXAMASAAA
      |MAMMMXMMMM
      |MXMXAXMASX""".stripMargin

  private def wordAt(grid: Input, start: Pos, dir: Dir, length: Int): String =
    start.goDir(dir).take(length).flatMap(grid.get).mkString

  private def isXMasCenter(grid: Input, center: Pos): Boolean =
    Dirs.Diag.count: dir =>
      grid.get(center.toDir(dir)).contains('M') &&
        grid.get(center.toDir(dir.flip)).contains('S')
    == 2

  override def part1(grid: Input): EResult =
    grid
      .allPosOf('X')
      .map(pos => Dirs.All.count(dir => wordAt(grid, pos, dir, "XMAS".length) == "XMAS"))
      .sum
      .toRight

  override def part2(grid: Input): EResult =
    // Previous corner-string version:
    // val xMasCorners = Set("SMMS", "MMSS", "MSSM", "SSMM")
    // grid
    //   .allPosOf('A')
    //   .map(pos => Dirs.Diag.map(d => pos.toDir(d)).flatMap(grid.get).mkString)
    //   .count(xMasCorners.contains)
    grid
      .allPosOf('A')
      .count(pos => isXMasCenter(grid, pos))
      .toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      sampleInput,
      Some(18) -> Some(9)
    )
  )

  override val expected: ExpectedResult = Some(2549) -> Some(2003)

@main def run(): Unit = Day04.runStandalone

//Year 2024 Day 04: Ceres Search
//   === TEST: Sample ===
// [V] Part 1: 18
// [V] Part 2: 9
//
//=== Running on Real Data ===
//Year 2024 Day 04: Ceres Search
//     Parse : [ 309.ms |  373,09KB ]
// [V] Part 1: [ 526.ms |    2,48MB ] -> 2549
// [V] Part 2: [ 878.ms |    4,13MB ] -> 2003
