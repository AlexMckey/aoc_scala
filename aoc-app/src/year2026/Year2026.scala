package year2026

import mckey_lib.aoc.*
import mckey_lib.aoc.given
import year2026.day01.Day01
import year2026.day02.Day02
import year2026.day03.Day03
import year2026.day04.Day04
import year2026.day04alt.Day04 as Day04Cols
import year2026.day05.Day05
import year2026.day05bfs.Day05 as Day05Bfs
import year2026.day05fast.Day05 as Day05Fast
import year2026.day06.Day06
import year2026.day07.Day07
import year2026.day07z3.Day07 as Day07Z3
import year2026.day07sparse.Day07 as Day07Sparse
import year2026.day08.Day08
import year2026.day09.Day09
import year2026.day09array.Day09 as Day09Array
import year2026.day09deduce.Day09 as Day09Deduce
import year2026.day10.Day10
import year2026.day10bucket.Day10 as Day10Bucket
import year2026.day12.Day12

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
      Day04Cols,
      Day05,
      Day05Bfs,
      Day05Fast,
      Day06,
      Day07,
      Day07Z3,
      Day07Sparse,
      Day08,
      Day09,
      Day09Array,
      Day09Deduce,
      Day10,
      Day10Bucket,
      Day12,
    )

  @main def main(): Unit = runAll()
