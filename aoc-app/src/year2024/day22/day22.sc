import year2024.day22.Day22

val part1Sample = """1
                    |10
                    |100
                    |2024""".stripMargin

val part2Sample = """1
                    |2
                    |3
                    |2024""".stripMargin

assert(Day22.part1(part1Sample.linesIterator.map(_.toLong).toList) == Right(37327623L))
assert(Day22.part2(part2Sample.linesIterator.map(_.toLong).toList) == Right(23))
