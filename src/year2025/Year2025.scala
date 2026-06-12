package year2025

import aoc_lib.aoc_sol.{AoCSol, SolId, YearRunner, defaultConfig}
import aoc_lib.parser.Parser
import year2025.day01.Day01
import year2025.day02.Day02
import year2025.day03.Day03
import year2026.day00.Day00

val YEAR = 2025

abstract class Year2025Day[Input](day: Int, title: String = "", alt: String = "")
                                 (using override val parser: Parser[Input])
  extends AoCSol[Input] { val id = SolId(YEAR, day, title, alt) }

object Year2025 extends YearRunner(YEAR, defaultConfig):
  override def solutions: List[AoCSol[?]] =
    List(
      Day01,
      Day02,
      Day03,
    )

  @main def main(): Unit = runAll()