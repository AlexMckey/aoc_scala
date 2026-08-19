package mckey_lib.aoc_sol

import mckey_lib.parser.Parsed

/** Pure definition of a puzzle solution, without run/IO infrastructure. */
trait SolSpec[Input]:

  val id: SolId

  def parse(input: String): Parsed[Input]

  def part1(data: Input): EResult =
    Left(AOCError.Unsolved())

  def part2(data: Input): EResult =
    Left(AOCError.Unsolved())

  val tests: List[TestCase] = List.empty

  val expected: ExpectedResult = ExpEmpty
