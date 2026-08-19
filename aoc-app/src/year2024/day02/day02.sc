import year2024.day02.*
import year2024.day02.given
import mckey_lib.aoc.*

val sample =
  """7 6 4 2 1
    |1 2 7 8 9
    |9 7 6 2 1
    |1 3 2 4 5
    |8 6 4 4 1
    |1 3 6 7 9""".stripMargin

val parsed = Parse.unsafe[Input](sample)

Day02.part1(parsed)
Day02.part2(parsed)

val withOneBadLevel =
  """16 10 13 15 17
    |13 18 15 16 17
    |10 13 15 19
    |17 18 13 15 16
    |17 10 13 15 16
    |10 13 15 18 9
    |10 13 15 18 11""".stripMargin

val parsedWithOneBadLevel = Parse.unsafe[Input](withOneBadLevel)

parsedWithOneBadLevel.map(report => Day02.part1(List(report)) -> Day02.part2(List(report)))
