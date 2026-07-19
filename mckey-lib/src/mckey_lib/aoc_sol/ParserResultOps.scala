package mckey_lib.aoc_sol

import mckey_lib.parser.Parsed

extension [A](parsed: Parsed[A])
  /** Converts parser errors into the AoC solution error type. */
  def toEResult: Either[AOCError, A] =
    parsed.left.map(error => AOCError.ParseError(error.toString))
