package year2024.day11alt

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.memo.{Cache, Memo}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2024.Year2024Day

type Input = List[Long]

given Parser[Input] = Parser.longs

object EvenDigitLong:
  def unapply(stone: Long): Option[(Long, Long)] =
    val digits = stone.toString
    Option.when(digits.length % 2 == 0):
      digits.splitAt(digits.length / 2) match
        case (left, right) => left.toLong -> right.toLong

object Day11 extends Year2024Day[Input](11, "Plutonian Pebbles", "memo"):

  private val sampleInput = "125 17"

  def countBlinkedStones(stones: List[Long], blinks: Int): Long =
    given Cache[(Long, Int), Long] = Cache.empty

    val count = Memo.recursive[(Long, Int), Long]: (key, recurse) =>
      key match
        case (_, 0) => 1L
        case (0L, remaining) => recurse(1L -> (remaining - 1))
        case (EvenDigitLong(left, right), remaining) =>
          recurse(left -> (remaining - 1)) + recurse(right -> (remaining - 1))
        case (stone, remaining) =>
          recurse((stone * 2024L) -> (remaining - 1))

    stones.map(stone => count(stone -> blinks)).sum

  override def part1(stones: Input): EResult =
    countBlinkedStones(stones, 25).toRight

  override def part2(stones: Input): EResult =
    countBlinkedStones(stones, 75).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Official sample",
      sampleInput,
      Some(55312L) -> None
    )
  )

  override val expected: ExpectedResult =
    Some(198075L) -> Some(235571309320764L)

@main def run(): Unit = Day11.runStandalone

//Year 2024 Day 11 memo: Plutonian Pebbles
//   === TEST: Official sample ===
// [V] Part 1: 55312
// [?] Part 2: 65601038650482
//
//=== Running on Real Data ===
//Year 2024 Day 11 memo: Plutonian Pebbles
//     Parse : [ 0.37ms | 385,91KB ]
// [V] Part 1: [ 6.93ms | 1,58MB ] -> 198075
// [V] Part 2: [ 261.ms | 51,43MB ] -> 235571309320764
