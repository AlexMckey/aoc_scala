# `mckey_lib.aoc`

Short import surface for Advent of Code solutions: the solution model, `Parse`, and runners.

`AoCSol[Input]` takes the parsed input type as a parameter. If `Parse[Input]`
exists, parsing is automatic. Custom formats use `@fmt` + `derives Parse`
(including enums). `parse` returns `Parsed[Input]`.
