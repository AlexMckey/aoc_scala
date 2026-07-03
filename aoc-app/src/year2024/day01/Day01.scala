package year2024.day01

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.*
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser

type Input = List[(Int, Int)]

given locationPairParser: Parser[(Int, Int)] = Parser.splitAs[(Int, Int)]("""\s+""")
given parser: Parser[Input] = Parser.lines

object Day01 extends Year2024Day[Input](1, "Historian Hysteria"):

  private def columns(data: Input): (List[Int], List[Int]) =
    data.unzip

  override def part1(data: Input): EResult =
    val (left, right) = columns(data)
    left.sorted
      .zip(right.sorted)
      .sumMap((a, b) => (a - b).abs)
      .toRight

  override def part2(data: Input): EResult =
    val (left, right) = columns(data)
    val rightCounts = right.toBag
    left.sumMap(id => id * rightCounts.getOrElse(id, 0)).toRight

  override val tests: List[TestCase] = List(
    TestCase("Sample", "3   4\n4   3\n2   5\n1   3\n3   9\n3   3", Some(11) -> Some(31)),
  )

  override val expected: ExpectedResult = Some(1151792) -> Some(21790168)

@main def run(): Unit = Day01.runStandalone

//Year 2024 Day 01: Historian Hysteria
//   === TEST: Sample ===
// [V] Part 1: 11
// [V] Part 2: 31
//
//=== Running on Real Data ===
//Year 2024 Day 01: Historian Hysteria
//     Parse : [ 36.2ms |    2,37MB ]
// [V] Part 1: [ 4.94ms |  229,87KB ] -> 1151792
// [V] Part 2: [ 10.6ms |  656,05KB ] -> 21790168
