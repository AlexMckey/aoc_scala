package year2024.day11

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.IterableOps.groupCount
import mckey_lib.collection.sumToMap
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2024.Year2024Day

type Input = List[Long]

given Parser[Input] = Parser.longs

object Day11 extends Year2024Day[Input](11, "Plutonian Pebbles"):

  private val sampleInput = "125 17"

  def blink(stone: Long): List[Long] =
    if stone == 0 then List(1L)
    else
      val digits = stone.toString
      if digits.length % 2 == 0 then
        val (left, right) = digits.splitAt(digits.length / 2)
        List(left.toLong, right.toLong)
      else List(stone * 2024L)

  def blinkWithCount(stones: Map[Long, Long]): Map[Long, Long] =
    (for
      (stone, count) <- stones.iterator
      next <- blink(stone)
    yield next -> count).sumToMap(identity)

  def countBlinkedStones(stones: List[Long], blinks: Int): Long =
    val start = stones.groupCount(identity).view.mapValues(_.toLong).toMap
    Iterator.iterate(start)(blinkWithCount).drop(blinks).next().values.sum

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

//Year 2024 Day 11: Plutonian Pebbles
//   === TEST: Official sample ===
// [V] Part 1: 55312
// [?] Part 2: 65601038650482
//
//=== Running on Real Data ===
//Year 2024 Day 11: Plutonian Pebbles
//     Parse : [ 0.25ms | 706,23KB ]
// [V] Part 1: [ 11.9ms | 3,72MB ] -> 198075
// [V] Part 2: [ 285.ms | 52,44MB ] -> 235571309320764
