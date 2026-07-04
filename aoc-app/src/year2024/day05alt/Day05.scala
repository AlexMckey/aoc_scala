package year2024.day05alt

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.sumMap
import mckey_lib.collection.IterableOps.middle
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser

case class Rule(before: Int, after: Int)
case class Input(rules: Set[Rule], updates: List[Vector[Int]])

given Parser[Rule] = Parser.splitAs[Rule]("\\|")
given Parser[Vector[Int]] = Parser.splitSeq[Int](",").map(_.toVector)
given Parser[Set[Rule]] = Parser.lines[Rule].map(_.toSet)
given Parser[List[Vector[Int]]] = Parser.lines[Vector[Int]]
given Parser[Input] = Parser.blocksAs[Input]

object Day05 extends Year2024Day[Input](5, "Print Queue", "ordering"):

  private val sampleInput =
    """47|53
      |97|13
      |97|61
      |97|47
      |75|29
      |61|13
      |75|53
      |29|13
      |97|29
      |53|29
      |61|53
      |97|53
      |61|29
      |47|13
      |75|47
      |97|75
      |47|61
      |75|61
      |47|29
      |75|13
      |53|13
      |
      |75,47,61,53,29
      |97,61,53,29,13
      |75,29,13
      |75,97,47,61,53
      |61,13,29
      |97,13,75,29,47""".stripMargin

  private def ordered(update: Vector[Int], rules: Set[Rule]): Vector[Int] =
    update.sortWith((left, right) => rules.contains(Rule(left, right)))

  private def isOrdered(update: Vector[Int], rules: Set[Rule]): Boolean =
    update == ordered(update, rules)

  override def part1(input: Input): EResult =
    input.updates
      .filter(isOrdered(_, input.rules))
      .sumMap(_.middle)
      .toRight

  override def part2(input: Input): EResult =
    input.updates
      .filterNot(isOrdered(_, input.rules))
      .sumMap(ordered(_, input.rules).middle)
      .toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      sampleInput,
      Some(143) -> Some(123)
    )
  )

  override val expected: ExpectedResult = Some(6267) -> Some(5184)

@main def run(): Unit = Day05.runStandalone

//Year 2024 Day 05 ordering: Print Queue
//   === TEST: Sample ===
// [V] Part 1: 143
// [V] Part 2: 123
//
//=== Running on Real Data ===
//Year 2024 Day 05 ordering: Print Queue
//     Parse : [ 51.1ms |    2,74MB ]
// [V] Part 1: [ 11.1ms |  575,32KB ] -> 6267
// [V] Part 2: [ 9.96ms |  568,99KB ] -> 5184
