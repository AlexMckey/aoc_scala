package mckey_lib

package object aoc:
  export mckey_lib.aoc_sol.{
    AOCError,
    AoCSol,
    Day,
    EResult,
    ExpEmpty,
    ExpectedResult,
    Result,
    SolId,
    TestCase,
    Year,
    YearRunner,
    toEResult
  }
  export mckey_lib.aoc_sol.input.{Config, defaultConfig}
  export mckey_lib.parser.{Parsed, Parser, ParserError}
  export mckey_lib.parser.Parser.given
