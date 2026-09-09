package year2025.day06

import mckey_lib.aoc.*
import mckey_lib.syntax.*
import year2025.Year2025Day

import scala.annotation.tailrec

@fmt("{rows:line}")
case class Input(rows: List[Line]) derives Parse

type Problems = Seq[(Char, List[Long])]

object Day06 extends Year2025Day[Input](6, "Trash Compactor"):

  private def solve(problems: Problems): Long =
    problems.map:
      case ('+', numbers) => numbers.sum
      case ('*', numbers) => numbers.product
      case (operation, _) => throw IllegalArgumentException(s"Unsupported operation '$operation'")
    .sum

  @tailrec
  private def chunks(columns: List[String], acc: List[List[Long]] = Nil): List[List[Long]] =
    columns match
      case Nil => acc.reverse
      case _ =>
        val (numbers, rest) = columns.span(_.nonEmpty)
        chunks(rest.drop(1), numbers.map(_.toLong) :: acc)

  override def part1(data: Input): EResult =
    val rows = data.rows.map(_.value)
    val numbers = rows.init.map(_.trim.split("\\s+").map(_.toLong).toList).transpose
    solve(rows.last.filterNot(_.isWhitespace).zip(numbers)).toRight

  override def part2(data: Input): EResult =
    val rows = data.rows.map(_.value)
    val numberRows = rows.init
    val width = numberRows.map(_.length).max
    val alignedRows = if numberRows.forall(_.length == width) then numberRows else numberRows.map(_.padTo(width, ' '))
    val columns = alignedRows.transpose.map(_.mkString.trim)
    solve(rows.last.filterNot(_.isWhitespace).zip(chunks(columns))).toRight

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

//Year 2025 Day 06: Trash Compactor
//   === TEST: Official sample ===
// [V] Part 1: 4277556
// [V] Part 2: 3263827
//   === TEST: Different horizontal and vertical values ===
// [V] Part 1: 31
// [V] Part 2: 60
//
//=== Running on Real Data ===
//Year 2025 Day 06: Trash Compactor
//     Parse : [ 1.23ms | 383,21KB ]
// [V] Part 1: [ 18.6ms |   1,02MB ] -> 5346286649122
// [V] Part 2: [ 14.9ms |   2,45MB ] -> 10389131401929
