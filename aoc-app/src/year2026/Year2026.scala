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

//*** Advent of Code 2026 ***
//
//*** Advent of Code 2026 - Tests summary ***
//Solutions : 19
//Tests     : 16/38 passed
//Status    : [?] 22 unverified or unsolved
//
//============================================================
//*** Advent of Code 2026 - Real data runs ***
//
//| Day | Alt   | Title                    | Correct | Total Time | Memory Used | Part1 Result | Part2 Result |
//|-----|-------|--------------------------|---------|------------|-------------|--------------|--------------|
//|   1 |       | Dusty Shed               |   [V]   |    11,46ms |      1,00MB |    145344468 |     11290448 |
//|   2 |       | Fulminating Farmland     |   [V]   |     1,56ms |       542KB |         3937 |         6397 |
//|   3 |       | Foggy Forest             |   [V]   |    61,88ms |     13,82MB |          400 |         2228 |
//|   4 |       | Perilous Pier            |   [V]   |    15,70ms |     16,43MB |         8221 |         1837 |
//|   4 | cols  | Perilous Pier            |   [V]   |    12,88ms |      1,25MB |         8221 |         1837 |
//|   5 |       | Rhythmic Factory         |   [V]   |    44,51ms |     14,00MB |        21813 |     41811222 |
//|   5 | bfs   | Rhythmic Factory         |   [V]   |    28,52ms |      7,27MB |        21813 |     41811222 |
//|   5 | fast  | Rhythmic Factory         |   [V]   |    20,85ms |      3,27MB |        21813 |     41811222 |
//|   6 |       | Obscured Airfield        |   [V]   |    35,78ms |      7,69MB |         1079 |        31,40 |
//|   7 |       | Lava Flows               |   [V]   |   283,84ms |     27,10MB |  10364,15127 |  17387,11625 |
//|   7 | z3    | Lava Flows               |   [V]   |   337,07ms |      2,95MB |  10364,15127 |  17387,11625 |
//|   7 | spars | Lava Flows               |   [V]   |      3,60s |     16,76MB |  10364,15127 |  17387,11625 |
//|   8 |       | Word Pass                |   [V]   |     0,65ms |       490KB | vvbgdvckbqrd | cqrkdgbvdgbv |
//|   9 |       | Peaceful Parlor          |   [V]   |   728,10ms |     80,82MB |   7968858132 |   8735546897 |
//|   9 | array | Peaceful Parlor          |   [V]   |   155,93ms |     19,27MB |   7968858132 |   8735546897 |
//|   9 | deduc | Peaceful Parlor          |   [V]   |      5,90s |     73,82MB |   7968858132 |   8735546897 |
//|  10 |       | Icy Expanse              |   [V]   |   709,85ms |     96,49MB |  48467607552 |   1118870972 |
//|  10 | bucke | Icy Expanse              |   [V]   |    70,48ms |     10,03MB |  48467607552 |   1118870972 |
//|  12 |       | Unfathomable Workshop    |   [?]   |   752,14ms |     41,03MB | 999931864271 | Not implemen |
