package year2019.day01

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.sumMap
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2019.Year2019Day

type Input = List[Int]

given Parser[Input] = Parser.ints

object Day01 extends Year2019Day[Input](1, "The Tyranny of the Rocket Equation"):

  private def fuelRequired(mass: Int): Int =
    mass / 3 - 2

  private def totalFuelRequired(mass: Int): Int =
    Iterator
      .iterate(fuelRequired(mass))(fuelRequired)
      .takeWhile(_ > 0)
      .sum

  override def part1(masses: Input): EResult =
    masses.sumMap(fuelRequired).toRight

  override def part2(masses: Input): EResult =
    masses.sumMap(totalFuelRequired).toRight

  override val tests: List[TestCase] = List(
    TestCase("Mass 12", "12", Some(2) -> Some(2)),
    TestCase("Mass 14", "14", Some(2) -> Some(2)),
    TestCase("Mass 1969", "1969", Some(654) -> Some(966)),
    TestCase("Mass 100756", "100756", Some(33583) -> Some(50346)),
  )

  override val expected: ExpectedResult =
    Some(3342351) -> Some(5010664)

@main def run(): Unit = Day01.runStandalone

//Year 2019 Day 01: The Tyranny of the Rocket Equation
//   === TEST: Mass 12 ===
// [V] Part 1: 2
// [V] Part 2: 2
//   === TEST: Mass 14 ===
// [V] Part 1: 2
// [V] Part 2: 2
//   === TEST: Mass 1969 ===
// [V] Part 1: 654
// [V] Part 2: 966
//   === TEST: Mass 100756 ===
// [V] Part 1: 33583
// [V] Part 2: 50346
//
//=== Running on Real Data ===
//Year 2019 Day 01: The Tyranny of the Rocket Equation
//     Parse : [ 2.01ms |  378,16KB ]
// [V] Part 1: [  2.3ms |  226,89KB ] -> 3342351
// [V] Part 2: [ 12.3ms |  116,62KB ] -> 5010664
