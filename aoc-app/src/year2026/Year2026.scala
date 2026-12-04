package year2026

import mckey_lib.aoc.*
import mckey_lib.aoc.given
import year2026.day01.Day01
import year2026.day02.Day02
import year2026.day03.Day03
import year2026.day04.Day04

val YEAR = 2026

abstract class Year2026Day[Input](day: Int, title: String = "", alt: String = "")
    (using AutoParse[Input])
    extends AoCSol[Input]:
  val id = SolId(YEAR, day, title, alt)

object Year2026 extends YearRunner(YEAR, summon[Config]):
  override def solutions: List[AoCSol[?]] =
    List(
      Day01,
      Day02,
      Day03,
      Day04,
    )

  @main def main(): Unit = runAll()
