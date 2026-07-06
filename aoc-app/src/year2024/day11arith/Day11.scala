package year2024.day11arith

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.IteratorOps.nth
import mckey_lib.collection.{sumMap, sumToMap}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.ops.IntOps.even
import mckey_lib.ops.LongOps.{**, /%, digits}
import mckey_lib.parser.Parser
import year2024.Year2024Day

type Input = List[Long]

given Parser[Input] = Parser.longs

object EvenStone:
  def unapply(stone: Long): Option[(Long, Long)] =
    val digitCount = stone.digits
    Option.when(digitCount.even):
      stone /% (10L ** (digitCount / 2))

object Day11 extends Year2024Day[Input](11, "Plutonian Pebbles", "arith"):

  private val sampleInput = "125 17"

  private def blink(stones: Map[Long, Long]): Map[Long, Long] =
    stones.iterator
      .flatMap:
        case (0L, count) =>
          Iterator.single(1L -> count)
        case (EvenStone(left, right), count) =>
          if left == right then Iterator.single(left -> (2L * count))
          else Iterator(left -> count, right -> count)
        case (stone, count) =>
          Iterator.single((stone * 2024L) -> count)
      .sumToMap(identity)

  def countBlinkedStones(stones: List[Long], blinks: Int): Long =
    val start = stones.iterator.map(_ -> 1L).sumToMap(identity)
    Iterator.iterate(start)(blink).nth(blinks).values.sumMap(identity)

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

//Year 2024 Day 11 arith: Plutonian Pebbles
//   === TEST: Official sample ===
// [V] Part 1: 55312
// [?] Part 2: 65601038650482
//
//=== Running on Real Data ===
//Year 2024 Day 11 arith: Plutonian Pebbles
//     Parse : [ 0.35ms | 388,48KB ]
// [V] Part 1: [ 11.1ms | 3,14MB ] -> 198075
// [V] Part 2: [ 201.ms | 37,37MB ] -> 235571309320764
