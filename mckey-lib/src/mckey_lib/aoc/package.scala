package mckey_lib

package object aoc:
  export mckey_lib.aoc_sol.{
    AOCError,
    AoCSol,
    AutoParse,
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
  export mckey_lib.parser.{
    Bits,
    Digits,
    Line,
    Parse,
    ParseError,
    Parsed,
    Rest,
    SelfDelimited,
    Sep,
    Word,
    fmt
  }
  export mckey_lib.parser.Parse.given
  export mckey_lib.geometry.grid.Pos.given
  export mckey_lib.geometry.grid.Pos3D.given
