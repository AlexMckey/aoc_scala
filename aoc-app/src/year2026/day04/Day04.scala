package year2026.day04

import mckey_lib.aoc.*
import mckey_lib.syntax.*
import year2026.Year2026Day

import scala.annotation.tailrec

type Input = List[Line]

object Day04 extends Year2026Day[Input](4, "Perilous Pier"):

  private def isPattern(source: String, patLen: Int): Boolean =
    @tailrec
    def rec(pat: String, i: Int): Boolean =
      if i >= source.length then true
      else (source(i), pat(i % patLen)) match
        case ('?', _) => rec(pat, i+1)
        case (c, '?') => rec(pat.updated(i % patLen, source(i)), i+1)
        case (c, p) if c == p => rec(pat, i+1)
        case _ => false
//      else if source(i) == '?' then rec(pat, i + 1)
//      else if pat(i % patLen) == '?' then rec(pat.updated(i % patLen, source(i)), i + 1)
//      else if source(i) == pat(i % patLen) then rec(pat, i + 1)
//      else false
    rec(source.take(patLen), patLen)

  private def findPatternLen(s: String): Int =
    (1 to s.length).findFirst(isPattern(s, _))

  override def part1(patterns: Input): EResult =
    patterns.map(l => findPatternLen(l.value)).sum.toRight

  override def part2(patterns: Input): EResult =
    findPatternLen(patterns.map(_.value).mkString("")).toRight

  override val tests: List[TestCase] = List(
    TestCase("Test1", "rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???", Some(16) -> None),
    TestCase("Test2", "rro??\n?g\n?g???\n??r?????\n??g?\n??\nyy?v?o\n???v\nb?g??\n?y??v?or\n????r?o\n??\n?????\n?r??v?r", None -> Some(16)),
  )

  override val expected: ExpectedResult = Some(8221) -> Some(1837)

@main def run(): Unit = Day04.runStandalone

//Year 2026 Day 04: Perilous Pier
//   === TEST: Test1 ===
// [V] Part 1: 16
// [?] Part 2: 29
//   === TEST: Test2 ===
// [?] Part 1: 31
// [V] Part 2: 16
//
//=== Running on Real Data ===
//Year 2026 Day 04: Perilous Pier
//     Parse : [ 9.80ms |    1,69MB ]
// [V] Part 1: [ 10.2ms |    1,69MB ] -> 8221
// [V] Part 2: [ 5.52ms |    1,75MB ] -> 1837
