package mckey_lib.aoc_sol

import mckey_lib.parser.Parser

/** Public base class for Advent of Code solutions. */
abstract class AoCSol[Input](using val parser: Parser[Input])
    extends RunnableAoCSol[Input]
