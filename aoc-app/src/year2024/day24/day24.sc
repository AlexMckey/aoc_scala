import mckey_lib.aoc.*
import year2024.day24.{Circuit, Day24}

val sample = """x00: 1
  |y00: 0
  |
  |x00 XOR y00 -> z00""".stripMargin

val parsed = Day24.parse(sample)
assert(parsed.map(Day24.part1) == Right(Right(1)))
// Day24.parse assumes valid input; a malformed string throws rather than Left.
