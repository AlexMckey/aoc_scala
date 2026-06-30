package year2026

import mckey_lib.aoc_sol.{AoCSol, SolId, YearRunner, defaultConfig}
import mckey_lib.parser.Parser
import year2026.day00.Day00

val YEAR = 2026

abstract class Year2026Day[Input](day: Int, title: String = "", alt: String = "")
                                 (using override val parser: Parser[Input])
  extends AoCSol[Input] { val id = SolId(YEAR, day, title, alt) }

object Year2026 extends YearRunner(YEAR, defaultConfig):
  override def solutions: List[AoCSol[?]] =
    List(
      Day00,
    )

  @main def main(): Unit = runAll()
