package year2024.day08alt

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.IterableOps.allPairs
import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.CharGrid
import mckey_lib.grid.CharGrid.given
import mckey_lib.ops.EitherOps.toRight

type Input = CharGrid

object Day08 extends Year2024Day[Input](8, "Resonant Collinearity", "all-pairs"):

  private val sampleInput =
    """............
      |........0...
      |.....0......
      |.......0....
      |....0.......
      |......A.....
      |............
      |............
      |........A...
      |.........A..
      |............
      |............""".stripMargin

  private def antennaGroups(board: Input): Iterable[Vector[Pos]] =
    board.iterator
      .collect { case (pos, frequency) if Character.isLetterOrDigit(frequency) => frequency -> pos }
      .toVector
      .groupMap(_._1)(_._2)
      .values

  override def part1(board: Input): EResult =
    antennaGroups(board)
      .flatMap: locations =>
        locations.allPairs.flatMap: (a, b) =>
          Vector(a + (a - b), b + (b - a)).filter(board.contains)
      .toSet
      .size
      .toRight

  override def part2(board: Input): EResult =
    antennaGroups(board)
      .flatMap: locations =>
        locations.allPairs.flatMap: (a, b) =>
          Iterator.iterate(a)(_ + (a - b)).takeWhile(board.contains) ++
            Iterator.iterate(b)(_ + (b - a)).takeWhile(board.contains)
      .toSet
      .size
      .toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      sampleInput,
      Some(14) -> Some(34)
    )
  )

  override val expected: ExpectedResult = Some(261) -> Some(898)

@main def run(): Unit = Day08.runStandalone

//Year 2024 Day 08 all-pairs: Resonant Collinearity
//   === TEST: Sample ===
// [V] Part 1: 14
// [V] Part 2: 34
//
//=== Running on Real Data ===
//Year 2024 Day 08 all-pairs: Resonant Collinearity
//     Parse : [ 3.19ms |  586,27KB ]
// [V] Part 1: [ 14.0ms |  686,74KB ] -> 261
// [V] Part 2: [ 11.2ms |  763,34KB ] -> 898
