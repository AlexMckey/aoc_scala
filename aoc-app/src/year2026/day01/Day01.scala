package year2026.day01

import year2026.Year2026Day
import mckey_lib.aoc.*
import mckey_lib.syntax.*

type Input = List[Long]

object Day01 extends Year2026Day[Input](1, "Dusty Shed"):
  override val tests: List[TestCase] = List(
    TestCase("Test1", "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76", Some(186276) -> Some(193050)),
  )

  override val expected: ExpectedResult = Some(145344468) -> Some(11290448)

  private def productByCount(data: Input, countOrder: Ordering[Int]): EResult =
    data.countItems.toList.sortBy(_._2)(using countOrder).take(3).productMap(_._1).toRight

  override def part1(data: Input): EResult =
    productByCount(data, Ordering.Int.reverse)

  override def part2(data: Input): EResult =
    productByCount(data, Ordering.Int)

@main def run(): Unit = Day01.runStandalone

//Year 2026 Day 01: Dusty Shed
//   === TEST: Test1 ===
// [V] Part 1: 186276
// [V] Part 2: 193050
//
//=== Running on Real Data ===
//Year 2026 Day 01: Dusty Shed
//     Parse : [ 13.0ms |  967,95KB ]
// [V] Part 1: [ 7.09ms |  228,95KB ] -> 145344468
// [V] Part 2: [ 3.84ms |  269,96KB ] -> 11290448
