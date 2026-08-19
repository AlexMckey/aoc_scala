import mckey_lib.aoc.*
import mckey_lib.maths.*
import year2025.day05.{CafeteriaInput, FreshIdRange}

val sample =
  """3-5
    |10-14
    |16-20
    |12-18
    |
    |1
    |5
    |8
    |11
    |17
    |32""".stripMargin

val input = Parse.unsafe[CafeteriaInput](sample)

val freshIds = IntervalSet.fromRanges(input.freshIdRanges.map(r => r.from -> r.to)*)

input.ids.map(freshIds.contains)
input.ids.count(freshIds.contains)
freshIds.size
freshIds.length
