package year2025.day05

import mckey_lib.aoc.*
import mckey_lib.maths.*
import mckey_lib.syntax.*
import year2025.Year2025Day

/** One fresh-ID range: `3-5`. */
@fmt("{from}-{to}")
case class FreshIdRange(from: Long, to: Long) derives Parse

/** Two blank-line blocks: ranges, then IDs. */
@fmt("{freshIdRanges:line}\n\n{ids:line}")
case class CafeteriaInput(freshIdRanges: List[FreshIdRange], ids: List[Long]) derives Parse

object Day05 extends Year2025Day[CafeteriaInput](5, "Cafeteria"):

  private def freshIds(data: CafeteriaInput): IntervalSet =
    IntervalSet.fromRanges(data.freshIdRanges.map(r => (r.from, r.to))*)

  override def part1(data: CafeteriaInput): EResult =
    val ids = freshIds(data)
    data.ids.count(ids.contains).toRight

  override def part2(data: CafeteriaInput): EResult =
    freshIds(data).length.toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Official sample",
      """3-5
        |10-14
        |16-20
        |12-18
        |
        |1
        |5
        |8
        |11
        |17
        |32""".stripMargin,
      Some(3) -> Some(14)
    )
  )

  override val expected: ExpectedResult =
    Some(613) -> Some(336495597913098L)

@main def run(): Unit = Day05.runStandalone

//Year 2025 Day 05: Cafeteria
//   === TEST: Official sample ===
// [V] Part 1: 3
// [V] Part 2: 14
//
//=== Running on Real Data ===
//Year 2025 Day 05: Cafeteria
//     Parse : [ 31.9ms | 735,79KB ]
// [V] Part 1: [ 11.6ms | 343,63KB ] -> 613
// [V] Part 2: [ 6.96ms | 220,75KB ] -> 336495597913098
