import mckey_lib.parser.Parser
import year2024.day24.{Circuit, Day24}
import year2024.day24.given

val sample = """x00: 1
  |y00: 0
  |
  |x00 XOR y00 -> z00""".stripMargin

val parsed = summon[Parser[Circuit]].parse(sample)
assert(parsed.map(Day24.part1) == Right(Right(1)))
assert(summon[Parser[Circuit]].parse("bad input").isLeft)
