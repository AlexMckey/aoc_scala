package mckey_lib

package object aoc:
  export mckey_lib.aoc_sol.{
    AOCError,
    AoCSol,
    Config,
    Day,
    EResult,
    ExpEmpty,
    ExpectedResult,
    Result,
    SolId,
    TestCase,
    Year,
    YearRunner,
    defaultConfig,
    toEResult
  }
  export mckey_lib.parser.{Parsed, Parser, ParserError}
  export mckey_lib.parser.Parser.given
  export mckey_lib.ops.EitherOps.toRight
