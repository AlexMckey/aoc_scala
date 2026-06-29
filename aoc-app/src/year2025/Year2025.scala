package year2025

import mckey_lib.aoc_sol.{AoCSol, SolId, YearRunner, defaultConfig}
import mckey_lib.parser.Parser
import year2025.day01.Day01
import year2025.day02.Day02
import year2025.day03.Day03
import year2025.day04.Day04
import year2025.day05.Day05
import year2025.day06.Day06
import year2025.day06alt.Day06 as Day06OperatorColumns
import year2025.day07.Day07
import year2025.day08.Day08
import year2025.day08alt.Day08 as Day08CachedEdges
import year2025.day09.Day09
import year2025.day10.Day10
import year2025.day11.Day11
import year2025.day11alt.Day11 as Day11WaypointProducts
import year2025.day12.Day12
import year2025.day12alt.Day12 as Day12PlacementSearch
import year2025.day12exact.Day12 as Day12ExactCover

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
      Day04,
      Day05,
      Day06,
      Day06OperatorColumns,
      Day07,
      Day08,
      Day08CachedEdges,
      Day09,
      Day10,
      Day11,
      Day11WaypointProducts,
      Day12,
      Day12PlacementSearch,
      Day12ExactCover,
    )

@main
def main(): Unit = Year2025.runAll()
