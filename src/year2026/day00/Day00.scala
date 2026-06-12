package year2026.day00

import year2026.Year2026Day
import aoc_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import aoc_lib.parser.Parser
import TestCase.RealCase
import aoc_lib.impl.EitherOps.toRight

given Parser[List[Int]] = Parser.ints

object Day00 extends Year2026Day[List[Int]](0, "Sample"):
  override val Tests: List[TestCase] = List(
    TestCase("Test1", "1,2,3,4,5,6,7,8,9", Some(45) -> Some(362880)),
  )

  override val Expected: ExpectedResult = Some(120) -> Some(20118067200L)

  override def part1(data: List[Int]): EResult =
    data.sum.toRight

  override def part2(data: List[Int]): EResult =
    data.map(_.toLong).product.toRight

@main def run(): Unit = Day00.runStandalone
