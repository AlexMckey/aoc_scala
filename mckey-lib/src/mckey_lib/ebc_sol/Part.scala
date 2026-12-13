package mckey_lib.ebc_sol

import mckey_lib.aoc_sol.AutoParse
import mckey_lib.parser.Parsed

/** One part of a quest.
  *
  * `Input` belongs to this part alone. The runner times `parse` and `solve`
  * through this path-dependent type, so the three parts do not need a shared
  * input type.
  */
trait PartSpec:
  type Input

  def parse(input: String): Parsed[Input]

  def solve(data: Input): EResult =
    Left(EbcError.Unsolved())

  def tests: List[PartTest] = Nil

  def expected: Option[Result] = None

/** Parsed input for one quest part.
  *
  * If `Parse[I]` is visible, [[parse]] uses it through the shared [[AutoParse]].
  * Otherwise provide `given Parse[I]` or override [[parse]]. A missing instance
  * is a runtime `ParseError`, not a compile error. There is no global
  * `Parse[String]` — use `List[Line]` for a list of physical lines, or a local
  * `given Parse[String]` when the part really consumes the whole file text.
  */
abstract class Part[I](using protected val autoParse: AutoParse[I]) extends PartSpec:
  type Input = I

  def parse(input: String): Parsed[Input] =
    autoParse.parse(input)
