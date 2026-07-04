package year2024.day02

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.IterableOps.slidingPairs
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.{Parser, ParserError}

type Report = List[Int]
type Input = List[Report]

given reportParser: Parser[Report] = Parser.splitSeq[Int]("""\s+""")
  .flatMap:
    case Nil    => Left(ParserError("Report must contain at least one level"))
    case levels => Right(levels)
given parser: Parser[Input] = Parser.nonEmptyLines

object Day02 extends Year2024Day[Input](2, "Red-Nosed Reports"):

  private def deltas(report: Report): Iterable[Int] =
    report.slidingPairs.map((a, b) => b - a)

  private def isSafe(report: Report): Boolean =
    val ds = deltas(report)
    ds.forall(d => d >= 1 && d <= 3) || ds.forall(d => d >= -3 && d <= -1)

  private def removeOne(report: Report): Iterable[Report] =
    report.indices.map(i => report.patch(i, Nil, 1))

  override def part1(reports: Input): EResult =
    reports.count(isSafe).toRight

  override def part2(reports: Input): EResult =
    reports.count(report => isSafe(report) || removeOne(report).exists(isSafe)).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      """7 6 4 2 1
        |1 2 7 8 9
        |9 7 6 2 1
        |1 3 2 4 5
        |8 6 4 4 1
        |1 3 6 7 9""".stripMargin,
      Some(2) -> Some(4)
    )
  )

  override val expected: ExpectedResult = Some(432) -> Some(488)

@main def run(): Unit = Day02.runStandalone

//Year 2024 Day 02: Red-Nosed Reports
//   === TEST: Sample ===
// [V] Part 1: 2
// [V] Part 2: 4
//
//=== Running on Real Data ===
//Year 2024 Day 02: Red-Nosed Reports
//     Parse : [ 44.8ms |    3,12MB ]
// [V] Part 1: [ 7.12ms |  690,35KB ] -> 432
// [V] Part 2: [ 12.3ms |    2,79MB ] -> 488
