package year2024.day19dp

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2024.Year2024Day

final case class Input(towels: List[String], designs: Array[String])

given Parser[List[String]] = Parser.splitSeq[String](", ")
given Parser[Array[String]] = Parser.lines[String].map(_.toArray)
given Parser[Input] = Parser.blocksAs[Input]

object Day19 extends Year2024Day[Input](19, "Linen Layout", "dp"):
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
    val ways = Array.fill(design.length + 1)(0L)
    ways(0) = 1L
    for
      idx <- design.indices
      if ways(idx) != 0
      towel <- towels
      if design.startsWith(towel, idx)
    do ways(idx + towel.length) += ways(idx)
    ways.last

  private def variations(input: Input): Array[Long] = input.designs.map(count(_, input.towels))

  override def part1(input: Input): EResult = variations(input).count(_ != 0).toRight
  override def part2(input: Input): EResult = variations(input).sum.toRight
  override val tests: List[TestCase] = List(TestCase("Official sample", sample, Some(6) -> Some(16L)))
  override val expected: ExpectedResult = Some(340) -> Some(717561822679428L)

@main def run(): Unit = Day19.runStandalone

//Year 2024 Day 19 dp: Linen Layout
//   === TEST: Official sample ===
// [V] Part 1: 6
// [V] Part 2: 16
//
//=== Running on Real Data ===
//Year 2024 Day 19 dp: Linen Layout
//     Parse : [ 26.8ms | 572,72KB ]
// [V] Part 1: [ 229.ms |   2,00MB ] -> 340
// [V] Part 2: [ 131.ms |   1,55MB ] -> 717561822679428
