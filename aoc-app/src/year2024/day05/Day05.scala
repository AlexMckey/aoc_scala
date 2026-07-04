package year2024.day05

import year2024.Year2024Day
import mckey_lib.aoc_sol.{AOCError, EResult, ExpectedResult, TestCase}
import mckey_lib.collection.IterableOps.middle
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import mckey_lib.traverse.TSort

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

  private def reorder(update: Vector[Int], rules: Set[Rule]): Either[AOCError, Vector[Int]] =
    val pages = update.toSet
    val dependencies =
      rules
        .collect:
          case Rule(before, after) if pages(before) && pages(after) => after -> before
        .groupMap(_._1)(_._2)

    TSort(update, dependencies)
      .left.map(AOCError.RuntimeError.apply)
      .map(_.toVector)

  private def middleSum(updates: Iterable[Vector[Int]]): Int =
    updates.map(_.middle).sum

  override def part1(input: Input): EResult =
    middleSum(input.updates.filter(isOrdered(_, input.rules))).toRight

  override def part2(input: Input): EResult =
    input.updates
      .filterNot(isOrdered(_, input.rules))
      .foldLeft(Right(Vector.empty[Vector[Int]]): Either[AOCError, Vector[Vector[Int]]]):
        (result, update) =>
          for
            acc     <- result
            ordered <- reorder(update, input.rules)
          yield acc :+ ordered
      .map(middleSum)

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
//     Parse : [ 286.ms |    2,73MB ]
// [V] Part 1: [ 159.ms |    2,44MB ] -> 6267
// [V] Part 2: [ 278.ms |    3,80MB ] -> 5184
