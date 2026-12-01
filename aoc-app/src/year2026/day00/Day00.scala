package year2026.day00

import year2026.Year2026Day
import mckey_lib.aoc.*
import mckey_lib.syntax.*

object Day00 extends Year2026Day[List[Int]](0, "Sample"):
  override val tests: List[TestCase] = List(
    TestCase("Test1", "1,2,3,4,5,6,7,8,9", Some(45) -> Some(362880)),
  )

  override val expected: ExpectedResult = Some(120) -> Some(20118067200L)

  override def part1(data: List[Int]): EResult =
    data.sum.toRight

  override def part2(data: List[Int]): EResult =
    data.map(_.toLong).product.toRight

@main def run(): Unit = Day00.runStandalone

//Year 2026 Day 00: Sample
//   === TEST: Test1 ===
// [V] Part 1: 45
// [V] Part 2: 362880
//
//=== Running on Real Data ===
//Year 2026 Day 00: Sample
//     Parse : [ 0.23ms |  381,37KB ]
// [V] Part 1: [ 0.59ms |  228,82KB ] -> 120
// [V] Part 2: [ 0.64ms |   76,29KB ] -> 20118067200
