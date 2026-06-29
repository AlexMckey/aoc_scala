package year2025.day05

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.intervals.IntervalSet
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2025.Year2025Day

type FreshIdRange = (Long, Long)

case class CafeteriaInput(freshIdRanges: List[FreshIdRange], ids: List[Long])

type Input = CafeteriaInput

given Parser[FreshIdRange] = Parser.splitAs[FreshIdRange]("-")

given freshIdRangeLines: Parser[List[FreshIdRange]] = Parser.lines[FreshIdRange]
given idLines: Parser[List[Long]] = Parser.lines[Long]
given Parser[Input] = Parser.blocksAs[Input]

object Day05 extends Year2025Day[Input](5, "Cafeteria"):

  private def freshIds(data: Input): IntervalSet =
    IntervalSet.fromRanges(data.freshIdRanges*)

  override def part1(data: Input): EResult =
    val ids = freshIds(data)
    data.ids.count(ids.contains).toRight

  override def part2(data: Input): EResult =
    freshIds(data).lengthBig.toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Official sample",
      """3-5
        |10-14
        |16-20
        |12-18
        |
        |1
        |5
        |8
        |11
        |17
        |32""".stripMargin,
      Some(3) -> Some(14)
    )
  )

  override val expected: ExpectedResult =
    Some(613) -> Some(BigInt("336495597913098"))

@main def run(): Unit = Day05.runStandalone

//Year 2025 Day 05: Cafeteria
//   === TEST: Official sample ===
// [V] Part 1: 3
// [V] Part 2: 14
//
//=== Running on Real Data ===
//Year 2025 Day 05: Cafeteria
//     Parse : [ 31.9ms | 735,79KB ]
// [V] Part 1: [ 11.6ms | 343,63KB ] -> 613
// [V] Part 2: [ 6.96ms | 220,75KB ] -> 336495597913098
