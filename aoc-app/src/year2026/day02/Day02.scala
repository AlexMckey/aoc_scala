package year2026.day02

import mckey_lib.aoc.*
import mckey_lib.syntax.*
import year2026.Year2026Day

type Input = List[Char]

object Day02 extends Year2026Day[Input](2, "Fulminating Farmland"):
  override val tests: List[TestCase] = List(
    TestCase("Test1", "obbvb", Some(16) -> None),
    TestCase("Test2", "roygbv", Some(11) -> None),
    TestCase("Test3", "vbgyor", Some(30) -> None),
    TestCase("Test4", "vvvvvv", Some(35) -> None),
    TestCase("Test5", "rybryb", None -> Some(32)),
    TestCase("Test6", "groovyyoyo", None -> Some(55)),
    TestCase("Test7", "roygbvroygbvroygbv", None -> Some(103)),
  )

  override val expected: ExpectedResult = Some(3937) -> Some(6397)

  private val colors = "roygbv"
  private val len = colors.length

  private val ring = colors :+ colors.head
  
  private def jump(ch: Char): Int = ring.indexOf(ch, 1)

  private def forward(from: Int, to: Int): Int =
    val delta = to - from
    if delta > 0 then delta else delta + len

  private def calcDistance(data: Input): Int =
    // val is = data.map(jump)
    // is.zip(is.tail)
    //   .map((p, n) => n - p)
    //   .fold(is.head): (acc, cur) =>
    //     acc + (if cur <= 0 then len + cur else cur)

    data.iterator.map(jump).foldLeft(0 -> 0) { case ((sum, from), to) =>
      (sum + forward(from, to), to)
    }._1


  override def part1(data: Input): EResult =
    calcDistance(data).toRight

  override def part2(data: Input): EResult =
    //calcDistance(data.sortBy(jump)(using Ordering.Int.reverse)).toRight
    
    // data.countItems.toList.map((ch, cnt) => cnt -> jump(ch))
    //   .sortBy(_._2)(using Ordering.Int.reverse)
    //   .fold(0 -> 0) { case ((acc_sum, acc_pos), (cur_cnt, cur_pos)) =>
    //     acc_sum + (cur_cnt - 1) * len + (if cur_pos == len then len else (len + cur_pos - acc_pos) % len) -> cur_pos
    //   }._1.toRight

    (jump(data.minBy(jump)) + (data.length - 1) * len).toRight

@main def run(): Unit = Day02.runStandalone

//Year 2026 Day 02: Fulminating Farmland
//   === TEST: Test1 ===
// [V] Part 1: 16
// [?] Part 2: 25
//   === TEST: Test2 ===
// [V] Part 1: 11
// [?] Part 2: 31
//   === TEST: Test3 ===
// [V] Part 1: 30
// [?] Part 2: 31
//   === TEST: Test4 ===
// [V] Part 1: 35
// [?] Part 2: 35
//   === TEST: Test5 ===
// [?] Part 1: 16
// [V] Part 2: 32
//   === TEST: Test6 ===
// [?] Part 1: 37
// [V] Part 2: 55
//   === TEST: Test7 ===
// [?] Part 1: 23
// [V] Part 2: 103
//
//=== Running on Real Data ===
//Year 2026 Day 02: Fulminating Farmland
//     Parse : [ 1.48ms |  382,05KB ]
// [V] Part 1: [ 2.32ms |  581,34KB ] -> 3937
// [V] Part 2: [ 5.39ms |    1,42MB ] -> 6397

// Optimazed
//Year 2026 Day 02: Fulminating Farmland                                                   
//    === TEST: Test1 ===                                                                   
//  [V] Part 1: 16
//  [?] Part 2: 25
//    === TEST: Test2 ===   
//  [V] Part 1: 11
//  [?] Part 2: 31
//    === TEST: Test3 ===   
//  [V] Part 1: 30
//  [?] Part 2: 31
//    === TEST: Test4 ===   
//  [V] Part 1: 35
//  [?] Part 2: 35
//    === TEST: Test5 ===   
//  [?] Part 1: 16
//  [V] Part 2: 32
//    === TEST: Test6 ===   
//  [?] Part 1: 37
//  [V] Part 2: 55
//    === TEST: Test7 ===   
//  [?] Part 1: 23
//  [V] Part 2: 103

// === Running on Real Data ===
// Year 2026 Day 02: Fulminating Farmland
//      Parse : [ 1.77ms |  372,95KB ]
//  [V] Part 1: [ 2.23ms |  346,67KB ] -> 3937
//  [V] Part 2: [ 1.34ms |   74,60KB ] -> 6397
