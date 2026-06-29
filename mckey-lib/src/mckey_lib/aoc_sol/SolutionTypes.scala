package mckey_lib.aoc_sol

type Year = Int
type Day = Int

type Result = Int | Long | BigInt | String

case class SolId(year: Year, day: Day, title: String = "", altId: String = "")

enum AOCError:
  case Unsolved(message: String = "Not implemented yet")
  case ParseError(message: String)
  case RuntimeError(message: String)
  case DataLoadError(message: String)

type EResult = Either[AOCError, Result]

given CanEqual[Result, Result] = CanEqual.derived

type ExpectedResult = (part1: Option[Result], part2: Option[Result])

val ExpEmpty: ExpectedResult = (None, None)

case class TestCase(
  testName: String,
  testInput: String,
  expected: ExpectedResult = (None, None)
)
