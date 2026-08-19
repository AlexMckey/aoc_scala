package mckey_lib.aoc_sol

import mckey_lib.parser.{Parse, ParseError, Parsed}

/** Optional automatic parser for a solution's [[AoCSol]] type parameter.
  *
  * If `Parse[A]` is in scope, it is used. Otherwise [[missing]] is selected and
  * the solution must provide `given Parse[A]` or override `parse`. The missing
  * fallback is a runtime `ParseError`, not a compile error — a forgotten
  * `derives Parse` only shows up when the day is executed.
  */
trait AutoParse[A]:
  def parse(input: String): Parsed[A]

trait AutoParseLowPriority:
  given missing[A]: AutoParse[A] with
    def parse(input: String): Parsed[A] =
      Left(
        ParseError(
          "No Parse instance for this type; provide given Parse[A] (use Parse.total for valid puzzle input)"
        )
      )

object AutoParse extends AutoParseLowPriority:
  given fromParse[A](using p: Parse[A]): AutoParse[A] with
    def parse(input: String): Parsed[A] = p.parse(input)
