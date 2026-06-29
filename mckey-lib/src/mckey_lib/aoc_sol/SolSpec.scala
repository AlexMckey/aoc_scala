package mckey_lib.aoc_sol

import mckey_lib.parser.{Parsed, Parser}

/** Pure definition of a puzzle solution, without run/IO infrastructure. */
trait SolSpec[Input]:

  val id: SolId

  given parser: Parser[Input]

  def parse(input: String): Parsed[Input] =
    parser.parse(input)

  def part1(data: Input): EResult =
    Left(AOCError.Unsolved())

  def part2(data: Input): EResult =
    Left(AOCError.Unsolved())

  val tests: List[TestCase] = List.empty

  val expected: ExpectedResult = ExpEmpty
