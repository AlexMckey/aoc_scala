package mckey_lib.aoc_sol

import mckey_lib.parser.Parsed

/** Public base class for Advent of Code solutions.
  *
  * `Input` is the value produced from puzzle input. If `Parse[Input]` exists,
  * [[parse]] uses it automatically. Otherwise provide `given Parse[Input]`
  * (prefer [[mckey_lib.parser.Parse.total]] for valid puzzle input) or override
  * [[parse]]. A missing instance is a runtime `ParseError`, not a compile error:
  * there is no `Parse[String]` — use `List[Line]` for a list of physical lines.
  */
abstract class AoCSol[Input](using protected val autoParse: AutoParse[Input])
    extends RunnableAoCSol[Input]:

  def parse(input: String): Parsed[Input] =
    autoParse.parse(input)
