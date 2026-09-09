package year2024.day19

import mckey_lib.aoc.*
import mckey_lib.syntax.*
import mckey_lib.memo.{Cache, Memo}
import year2024.Year2024Day

@fmt("{towels:, }\n\n{designs:line}")
case class Input(towels: List[Word], designs: List[Word]) derives Parse

object Day19 extends Year2024Day[Input](19, "Linen Layout"):
  private val sample =
    """r, wr, b, g, bwu, rb, gb, br
      |
      |brwrr
      |bggr
      |gbbr
      |rrbgbr
      |ubwu
      |bwurrg
      |brgr
      |bbrgwb""".stripMargin

  private def count(design: String, towels: List[String]): Long =
    given Cache[Int, Long] = Cache.empty
    val rec = Memo.recursive[Int, Long]: (idx, recur) =>
      if idx == design.length then 1L
      else towels.iterator.filter(design.startsWith(_, idx)).map(t => recur(idx + t.length)).sum
    rec(0)

  private def variations(input: Input): Array[Long] =
    val towels = input.towels.map(_.value)
    input.designs.iterator.map(d => count(d.value, towels)).toArray

  override def part1(input: Input): EResult = variations(input).count(_ != 0).toRight
  override def part2(input: Input): EResult = variations(input).sum.toRight
  override val tests: List[TestCase] = List(TestCase("Official sample", sample, Some(6) -> Some(16L)))
  override val expected: ExpectedResult = Some(340) -> Some(717561822679428L)

@main def run(): Unit = Day19.runStandalone

//Year 2024 Day 19: Linen Layout
//   === TEST: Official sample ===
// [V] Part 1: 6
// [V] Part 2: 16
//
//=== Running on Real Data ===
//Year 2024 Day 19: Linen Layout
//     Parse : [ 8.45ms | 577,32KB ]
// [V] Part 1: [ 208.ms |   3,52MB ] -> 340
// [V] Part 2: [ 132.ms | 957,75KB ] -> 717561822679428
