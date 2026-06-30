package year2019

import mckey_lib.aoc_sol.{AoCSol, SolId, YearRunner, defaultConfig}
import mckey_lib.parser.Parser
import year2019.day01.Day01
import year2019.day02.Day02
import year2019.day03.Day03
import year2019.day04.Day04
import year2019.day05.Day05
import year2019.day06.Day06
import year2019.day06graph.Day06 as Day06Graph
import year2019.day06parents.Day06 as Day06Parents
import year2019.day07.Day07
import year2019.day08.Day08
import year2019.day08linear.Day08 as Day08Linear
import year2019.day09.Day09
import year2019.day10.Day10
import year2019.day10rotating.Day10Rotating
import year2019.day11.Day11

val YEAR = 2019

abstract class Year2019Day[Input](day: Int, title: String = "", alt: String = "")
                                 (using override val parser: Parser[Input])
  extends AoCSol[Input]:
  val id: SolId = SolId(YEAR, day, title, alt)

object Year2019 extends YearRunner(YEAR, defaultConfig):
  override def solutions: List[AoCSol[?]] =
    List(
      Day01,
      Day02,
      Day03,
      Day04,
      Day05,
      Day06,
      Day06Parents,
      Day06Graph,
      Day07,
      Day08,
      Day08Linear,
      Day09,
      Day10,
      Day10Rotating,
      Day11,
    )

  @main def main(): Unit = runAll()
