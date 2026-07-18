package year2024

import mckey_lib.aoc_sol.{AoCSol, SolId, YearRunner, defaultConfig}
import mckey_lib.parser.Parser
import year2024.day01.Day01
import year2024.day02.Day02
import year2024.day03.Day03
import year2024.day04.Day04
import year2024.day05.Day05
import year2024.day05alt.Day05 as Day05Ordering
import year2024.day06.Day06
import year2024.day07.Day07
import year2024.day08.Day08
import year2024.day08alt.Day08 as Day08AllPairs
import year2024.day09.Day09
import year2024.day09alt.Day09 as Day09Segments
import year2024.day09unfold.Day09 as Day09Unfold
import year2024.day10.Day10
import year2024.day10dp.Day10 as Day10Dp
import year2024.day11.Day11
import year2024.day11arith.Day11 as Day11Arith
import year2024.day11alt.Day11 as Day11Memo
import year2024.day12.Day12
import year2024.day13.Day13
import year2024.day14.Day14
import year2024.day15.Day15
import year2024.day16.Day16
import year2024.day16alt.Day16 as Day16Paths
import year2024.day17.Day17
import year2024.day17formula.Day17 as Day17Formula
import year2024.day18.Day18
import year2024.day19.Day19
import year2024.day19dp.Day19 as Day19Dp
import year2024.day20.Day20
import year2024.day20alt.Day20 as Day20DualBfs
import year2024.day21.Day21
import year2024.day21alt.Day21 as Day21DfsPaths
import year2024.day22.Day22
import year2024.day23.Day23
import year2024.day24.Day24
import year2024.day24topology.Day24Topology
import year2024.day25.Day25

val YEAR = 2024

abstract class Year2024Day[Input](day: Int, title: String = "", alt: String = "")
                                 (using override val parser: Parser[Input])
  extends AoCSol[Input] { val id = SolId(YEAR, day, title, alt) }

object Year2024 extends YearRunner(YEAR, defaultConfig):
  override def solutions: List[AoCSol[?]] =
    List(
      Day01,
      Day02,
      Day03,
      Day04,
      Day05,
      Day05Ordering,
      Day06,
      Day07,
      Day08,
      Day08AllPairs,
      Day09,
      Day09Segments,
      Day09Unfold,
      Day10,
      Day10Dp,
      Day11,
      Day11Arith,
      Day11Memo,
      Day12,
      Day13,
      Day14,
      Day15,
      Day16,
      Day16Paths,
      Day17,
      Day17Formula,
      Day18,
      Day19,
      Day19Dp,
      Day20,
      Day20DualBfs,
      Day21,
      Day21DfsPaths,
      Day22,
      Day23,
      Day24,
      Day24Topology,
      Day25,
    )

@main
def main(): Unit = Year2024.runAll()
