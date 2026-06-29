package year2025.day06alt

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.ops.StringOps.slicesFrom
import mckey_lib.parser.Parser
import year2025.Year2025Day

case class Problem(operation: Char, rows: List[String])
type Input = List[Problem]

given Parser[Input] = Parser.lines[String].map:
  case Nil =>
    Nil
  case lines =>
    val numberRows = lines.init
    val operationRow = lines.last
    val starts = operationRow.indices.filter(i => operationRow(i) == '+' || operationRow(i) == '*').toVector
    val width = (operationRow +: numberRows).map(_.length).max
    val problemRows =
      numberRows
        .map(_.padTo(width, ' ').slicesFrom(starts))
        .transpose
    starts.zip(problemRows).map((start, rows) => Problem(operationRow(start), rows)).toList

object Day06 extends Year2025Day[Input](6, "Trash Compactor", "opcol"):

  private def calculate(operation: Char, numbers: Iterable[Long]): Long =
    operation match
      case '+' => numbers.sum
      case '*' => numbers.product
      case _   => throw IllegalArgumentException(s"Unsupported operation '$operation'")

  override def part1(problems: Input): EResult =
    problems
      .map(problem => calculate(problem.operation, problem.rows.map(_.trim.toLong)))
      .sum
      .toRight

  override def part2(problems: Input): EResult =
    problems
      .map: problem =>
        val numbers =
          problem.rows.transpose
            .map(_.mkString.trim)
            .filter(_.nonEmpty)
            .map(_.toLong)
        calculate(problem.operation, numbers)
      .sum
      .toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Official sample",
      """123 328  51 64
        | 45 64  387 23
        |  6 98  215 314
        |*   +   *   +  """.stripMargin,
      Some(4277556L) -> Some(3263827L)
    ),
    TestCase(
      "Different horizontal and vertical values",
      """12 3
        | 4 5
        |+  *""".stripMargin,
      Some(31L) -> Some(60L)
    )
  )

  override val expected: ExpectedResult =
    Some(5346286649122L) -> Some(10389131401929L)

@main def run(): Unit = Day06.runStandalone

//Year 2025 Day 06 opcol: Trash Compactor
//   === TEST: Official sample ===
// [V] Part 1: 4277556
// [V] Part 2: 3263827
//   === TEST: Different horizontal and vertical values ===
// [V] Part 1: 31
// [V] Part 2: 60
//
//=== Running on Real Data ===
//Year 2025 Day 06 opcol: Trash Compactor
//     Parse : [ 14.9ms |   1,28MB ]
// [V] Part 1: [ 10.0ms | 784,70KB ] -> 5346286649122
// [V] Part 2: [ 35.4ms |   2,86MB ] -> 10389131401929
