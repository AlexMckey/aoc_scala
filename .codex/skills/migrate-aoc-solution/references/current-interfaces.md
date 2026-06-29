# Current AoC Migration Interfaces

Use the repository source as the final authority. These are navigation anchors and target shapes, not duplicated API documentation.

## Authoritative files

- `mckey-lib/src/mckey_lib/aoc_sol/AoCSol.scala` — `AoCSol[Input]`
- `mckey-lib/src/mckey_lib/aoc_sol/SolutionTypes.scala` — `SolId`, `EResult`, `ExpectedResult`, `TestCase`
- `mckey-lib/src/mckey_lib/aoc_sol/execution/ExecutionTypes.scala` — execution results and performance metrics
- `mckey-lib/src/mckey_lib/aoc_sol/input/Config.scala` — input location and loader configuration
- `mckey-lib/src/mckey_lib/parser/ReadParser.scala` — `Parser`, `ParserError`, combinators
- `mckey-lib/src/mckey_lib/aoc_sol/execution/SolutionRunner.scala` — standalone and year execution
- `aoc-app/src/year2025/Year2025.scala` — current typed year base and registration
- `aoc-app/src/year2025/day01/Day01.scala` — line parser plus custom token parser
- `aoc-app/src/year2025/day02/Day02.scala` — `splitSeq` and `splitAs`
- `aoc-app/src/year2026/day00/Day00.scala` — minimal current solution

## Target shape

```scala
package yearYYYY.dayDD

import yearYYYY.YearYYYYDay
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.parser.Parser
import mckey_lib.ops.EitherOps.toRight

type Input = ...

given Parser[Input] = ...

object DayDD extends YearYYYYDay[Input](DD, "Title"):
  override def part1(data: Input): EResult =
    result.toRight

  override def part2(data: Input): EResult =
    result.toRight

  override val tests: List[TestCase] = List(
    TestCase("Sample", sampleInput, Some(samplePart1) -> Some(samplePart2))
  )

  override val expected: ExpectedResult =
    Some(realPart1) -> Some(realPart2)

@main def run(): Unit = DayDD.runStandalone
```

## Alternative solution

Pass the variant through the year base constructor:

```scala
object DayDDAlternative
    extends YearYYYYDay[Input](DD, "Title", "descriptive-alt"):
  ...
```

`SolId` uses the exact field name `altId`, not `altID`.

Keep alternatives independently registered in `YearYYYY.solutions`. Prefer a separate package such as `yearYYYY.dayDDalt` when two objects would otherwise have confusing names or overlapping package-level givens.

## Parser migration map

| Legacy or manual operation | Current parser choice |
|---|---|
| `Read.lines` | `Parser.lines` |
| `Read.ints` | `Parser.ints` |
| `Read.longs` | `Parser.longs` |
| split a list by delimiter | `Parser.splitSeq(delimiter)` |
| split fields into tuple/case class | `Parser.splitAs[T](delimiter)` |
| regex capture groups into a value | `Parser.matchedAs[T](regex)` |
| extract repeated regex matches | `Parser.matchedSeq[A](regex)` |
| transform parsed value | `parser.map(...)` |
| custom atomic token | `given Parser[Token] = s => ...` |

`Parser.lines` preserves whitespace and empty physical lines. Use
`Parser.nonEmptyLines` when empty lines should be skipped. Structural
combinators do not trim fragments; primitive numeric parsers handle surrounding
whitespace, and `.trimmed` provides explicit normalization. `splitAs` treats
empty fields as significant.

## Result migration

Legacy parts may return raw `Int`, `Long`, `BigInt`, or `String`. Current parts return:

```scala
type EResult = Either[AOCError, Result]
```

Wrap successful values with the repository's `toRight` extension or `Right(value)`. Represent plausible domain failures explicitly instead of returning an error string as a successful puzzle answer.

## Shared dependency rule

Before copying a legacy helper:

1. search `mckey_lib` for an equivalent;
2. identify every old solution using the helper;
3. decide whether it belongs in the named day package or reusable library;
4. add focused uTest coverage if it becomes public reusable library code.

For 2019 Intcode days, treat the Intcode computer as a shared migration unit. Avoid creating divergent day-local copies for days 2, 5, and 7.
