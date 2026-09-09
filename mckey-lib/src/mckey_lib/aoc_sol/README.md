# `mckey_lib.aoc_sol`

Advent of Code infrastructure: `AoCSol[Input]`, puzzle input, sample cases,
expected answers, and runners.

`parse` returns `Parsed[Input]` (`Either[ParseError, Input]`). If `Parse[Input]`
exists it is used automatically. A missing instance is a **runtime**
`ParseError` (`AutoParse.missing`), not a compile error — a forgotten
`derives Parse` or `List[String]` instead of `List[Line]` only shows up when
the day runs. There is no `Parse[String]`.

```scala
object Day01 extends Year2025Day[List[Int]](1, "Title"):
  def part1(data: List[Int]) = ...

@fmt("{from}-{to}")
case class IdRange(from: Long, to: Long) derives Parse
```

Production day parsers assume valid puzzle input. Keep malformed-input checks
in the day-local `.sc` worksheet.
