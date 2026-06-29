package year2019.day04

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.IterableOps.slidingPairs
import mckey_lib.collection.VectorOps.groupWhen
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2019.Year2019Day

type Input = (from: Int, to: Int)

given Parser[Input] = Parser.splitAs[Input]("-")

object Day04 extends Year2019Day[Input](4, "Secure Container"):

  extension (num: Int)
    private def isValidPassword(checks: Seq[String => Boolean]): Boolean =
      val password = num.toString
      checks.forall(_(password))

  private def isSixDigitNumber(password: String): Boolean =
    password.length == 6 && password.forall(_.isDigit)

  private def neverDecreases(password: String): Boolean =
    password.slidingPairs.forall(_ <= _)

  private def hasAdjacentPair(password: String): Boolean =
    password.slidingPairs.exists(_ == _)

  private def hasExactPair(password: String): Boolean =
    password.toVector.groupWhen(_ == _).exists(_.size == 2)

  private val validChecks1: Seq[String => Boolean] =
    List(isSixDigitNumber, neverDecreases, hasAdjacentPair)

  private val validChecks2: Seq[String => Boolean] =
    hasExactPair +: validChecks1

  private def countValidPasswords(range: Input, checks: Seq[String => Boolean]): Int =
    (range.from to range.to).count(_.isValidPassword(checks))

  override def part1(range: Input): EResult =
    countValidPasswords(range, validChecks1).toRight

  override def part2(range: Input): EResult =
    countValidPasswords(range, validChecks2).toRight

  override val tests: List[TestCase] = List(
    TestCase("Part 1 accepts 111111", "111111-111111", Some(1) -> Some(0)),
    TestCase("Part 1 rejects decreasing digits", "223450-223450", Some(0) -> Some(0)),
    TestCase("Part 1 rejects missing pair", "123789-123789", Some(0) -> Some(0)),
    TestCase("Part 2 accepts exact pair", "112233-112233", Some(1) -> Some(1)),
    TestCase("Part 2 rejects larger group only", "123444-123444", Some(1) -> Some(0)),
    TestCase("Part 2 accepts exact pair inside larger groups", "111122-111122", Some(1) -> Some(1)),
  )

  override val expected: ExpectedResult =
    Some(544) -> Some(334)

@main def run(): Unit = Day04.runStandalone

//Year 2019 Day 04: Secure Container
//   === TEST: Part 1 accepts 111111 ===
// [V] Part 1: 1
// [V] Part 2: 0
//   === TEST: Part 1 rejects decreasing digits ===
// [V] Part 1: 0
// [V] Part 2: 0
//   === TEST: Part 1 rejects missing pair ===
// [V] Part 1: 0
// [V] Part 2: 0
//   === TEST: Part 2 accepts exact pair ===
// [V] Part 1: 1
// [V] Part 2: 1
//   === TEST: Part 2 rejects larger group only ===
// [V] Part 1: 1
// [V] Part 2: 0
//   === TEST: Part 2 accepts exact pair inside larger groups ===
// [V] Part 1: 1
// [V] Part 2: 1
//
//=== Running on Real Data ===
//Year 2019 Day 04: Secure Container
//     Parse : [ 0.26ms |  367,85KB ]
// [V] Part 1: [ 264.ms |   71,02MB ] -> 544
// [V] Part 2: [ 395.ms |   29,01MB ] -> 334
