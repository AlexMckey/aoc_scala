package year2024.day05

import year2024.Year2024Day
import mckey_lib.aoc_sol.{AOCError, EResult, ExpectedResult, TestCase}
import mckey_lib.collection.sumMap
import mckey_lib.collection.IterableOps.middle
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import mckey_lib.traverse.TSort

import scala.annotation.tailrec

case class Rule(before: Int, after: Int)
case class Input(rules: Set[Rule], updates: List[Vector[Int]])

given Parser[Rule] = Parser.splitAs[Rule]("\\|")
given Parser[Vector[Int]] = Parser.splitSeq[Int](",").map(_.toVector)
given Parser[Set[Rule]] = Parser.lines[Rule].map(_.toSet)
given Parser[List[Vector[Int]]] = Parser.lines[Vector[Int]]
given Parser[Input] = Parser.blocksAs[Input]

object Day05 extends Year2024Day[Input](5, "Print Queue"):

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

  private def isOrdered(update: Vector[Int], rules: Set[Rule]): Boolean =
    val positions = update.zipWithIndex.toMap
    rules.forall: rule =>
      positions.get(rule.before).zip(positions.get(rule.after)).forall(_ < _)

  private def reorderedMiddle(update: Vector[Int], rules: Set[Rule]) =
    val pages = update.toSet
    val dependencies =
      rules
        .collect:
          case Rule(before, after) if pages(before) && pages(after) => after -> before
        .groupMap(_._1)(_._2)

    TSort(update, dependencies)
      .left.map(AOCError.RuntimeError.apply)
      .map(_.middle)

  private def middleSum(updates: Iterable[Vector[Int]]): Int =
    updates.sumMap(_.middle)

  @tailrec
  private def sumReorderedMiddles(updates: List[Vector[Int]], rules: Set[Rule], acc: Int = 0): EResult =
    updates match
      case Nil => acc.toRight
      case update :: tail =>
        reorderedMiddle(update, rules) match
          case Left(error)   => Left(error)
          case Right(middle) => sumReorderedMiddles(tail, rules, acc + middle)

  override def part1(input: Input): EResult =
    middleSum(input.updates.filter(isOrdered(_, input.rules))).toRight

  override def part2(input: Input): EResult =
    sumReorderedMiddles(input.updates.filterNot(isOrdered(_, input.rules)), input.rules)

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      sampleInput,
      Some(143) -> Some(123)
    )
  )

  override val expected: ExpectedResult = Some(6267) -> Some(5184)

@main def run(): Unit = Day05.runStandalone

//Year 2024 Day 05: Print Queue
//   === TEST: Sample ===
// [V] Part 1: 143
// [V] Part 2: 123
//
//=== Running on Real Data ===
//Year 2024 Day 05: Print Queue
//     Parse : [ 171.ms |    2,75MB ]
// [V] Part 1: [ 216.ms |    2,45MB ] -> 6267
// [V] Part 2: [ 235.ms |    3,77MB ] -> 5184
