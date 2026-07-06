package year2024.day08

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.CharGrid
import mckey_lib.grid.CharGrid.given
import mckey_lib.ops.EitherOps.toRight

type Input = CharGrid

object Day08 extends Year2024Day[Input](8, "Resonant Collinearity"):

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

  private def antennaGroups(grid: Input): Iterable[Vector[Pos]] =
    grid.iterator
      .collect { case (pos, frequency) if frequency != '.' => frequency -> pos }
      .toVector
      .groupMap(_._1)(_._2)
      .values

  private def pairAntinodes(grid: Input, a: Pos, b: Pos): Iterator[Pos] =
    val delta = b - a
    Iterator(a - delta, b + delta).filter(grid.contains)

  private def resonantAntinodes(grid: Input, a: Pos, b: Pos): Iterator[Pos] =
    val delta = b - a
    Iterator.iterate(a)(_ - delta).takeWhile(grid.contains) ++
      Iterator.iterate(b)(_ + delta).takeWhile(grid.contains)

  private def antinodeCount(
      grid: Input,
      findAntinodes: (Input, Pos, Pos) => Iterator[Pos]
  ): Int =
    antennaGroups(grid)
      .iterator
      .flatMap: positions =>
        positions.combinations(2).flatMap:
          case Vector(a, b) => findAntinodes(grid, a, b)
          case _            => Iterator.empty
      .toSet
      .size

  override def part1(grid: Input): EResult =
    antinodeCount(grid, pairAntinodes).toRight

  override def part2(grid: Input): EResult =
    antinodeCount(grid, resonantAntinodes).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      sampleInput,
      Some(14) -> Some(34)
    )
  )

  override val expected: ExpectedResult = Some(261) -> Some(898)

@main def run(): Unit = Day08.runStandalone

//Year 2024 Day 08: Resonant Collinearity
//   === TEST: Sample ===
// [V] Part 1: 14
// [V] Part 2: 34
//
//=== Running on Real Data ===
//Year 2024 Day 08: Resonant Collinearity
//     Parse : [ 5.06ms |  586,91KB ]
// [V] Part 1: [ 22.3ms |  810,68KB ] -> 261
// [V] Part 2: [ 15.8ms |  805,46KB ] -> 898
