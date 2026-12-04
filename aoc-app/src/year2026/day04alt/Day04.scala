package year2026.day04alt

import mckey_lib.aoc.*
import mckey_lib.syntax.*
import year2026.Year2026Day

type Input = List[Line]

object Day04 extends Year2026Day[Input](4, "Perilous Pier", "cols"):

  /** Smallest `k` such that every column `i % k` holds at most one concrete letter. `?` matches any letter. */
  private def patternLen(s: String): Int =
    val n = s.length
    def repeats(k: Int): Boolean =
      (0 until k).forall: r =>
        var seen = '?'
        var i = r
        var ok = true
        while i < n && ok do
          val c = s.charAt(i)
          if c != '?' then
            if seen == '?' then seen = c
            else ok = seen == c
          i += k
        ok
    (1 to n).findFirst(repeats)

  override def part1(patterns: Input): EResult =
    patterns.iterator.map(l => patternLen(l.value)).sum.toRight

  override def part2(patterns: Input): EResult =
    patternLen(patterns.iterator.map(_.value).mkString).toRight

  override val tests: List[TestCase] = List(
    TestCase("Test1", "rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???", Some(16) -> None),
    TestCase("Test2", "rro??\n?g\n?g???\n??r?????\n??g?\n??\nyy?v?o\n???v\nb?g??\n?y??v?or\n????r?o\n??\n?????\n?r??v?r", None -> Some(16)),
  )

  override val expected: ExpectedResult = Some(8221) -> Some(1837)

@main def run(): Unit = Day04.runStandalone

//Year 2026 Day 04 cols: Perilous Pier
//   === TEST: Test1 ===
// [V] Part 1: 16
// [?] Part 2: 29
//   === TEST: Test2 ===
// [?] Part 1: 31
// [V] Part 2: 16
//
//=== Running on Real Data ===
//Year 2026 Day 04 cols: Perilous Pier
//     Parse : [ 10.5ms |    1,67MB ]
// [V] Part 1: [ 10.7ms |    1,45MB ] -> 8221
// [V] Part 2: [ 2.89ms |  186,84KB ] -> 1837
