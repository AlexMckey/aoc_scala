package year2025.day03

import year2025.Year2025Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser

import scala.annotation.tailrec

type Bank = List[Int]
type DataType = List[Bank]
given Parser[List[Int]] = _.map(_.asDigit).toList.toRight
given given_read: Parser[DataType] = Parser.lines

object Day03 extends Year2025Day[DataType](3, "Lobby"):

  def findMaxJoltage(bank: Bank, cnt: Int = 12): Long =
    @tailrec
    def rec(b: Bank, idx: Int, acc: Long = 0L): Long =
      if idx == 0 then acc * 10 + b.max
      else
        val m = b.dropRight(idx).max
        rec(b.drop(b.indexOf(m) + 1), idx - 1,  acc * 10 + m)
    rec(bank, cnt - 1)

  override def part1(banks: DataType): EResult =
    banks.map(findMaxJoltage(_,2)).sum.toRight

  override def part2(banks: DataType): EResult =
    banks.map(findMaxJoltage(_,12)).sum.toRight

  override val tests: List[TestCase] = List(
    TestCase("Test1", "987654321111111\n811111111111119\n234234234234278\n818181911112111", Some(357) -> Some(3121910778619L)),
  )

  override val expected: ExpectedResult = Some(16812L) -> Some(166345822896410L)

@main def run(): Unit = Day03.runStandalone

//Year 2025 Day 03: Lobby
//   === TEST: Test1 ===
// [V] Part 1: 357
// [V] Part 2: 3121910778619
//
//=== Running on Real Data ===
//Year 2025 Day 03: Lobby
//     Parse : [ 7.11ms |  871,77KB ]
// [V] Part 1: [ 9.22ms |  552,89KB ] -> 16812
// [V] Part 2: [ 7.01ms |    1,62MB ] -> 166345822896410
