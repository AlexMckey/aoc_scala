# AGENTS.md

## Project Goal

This repository is a Scala 3 workspace for puzzle sites including Advent of Code and
Everybody Codes.

Its goals are:

- keep individual puzzle solutions quick to write and easy to run;
- grow a reusable `mckey_lib` with reliable parsers, graph/search algorithms,
  geometry helpers, collections utilities, and tests;
- keep site-specific execution models isolated in packages such as
  `mckey_lib.aoc_sol` and `mckey_lib.ebc_sol`.

Low ceremony, readable solution code, and predictable behavior are preferred over
framework-heavy architecture.

## Tech Stack

- Scala 3.8.4
- Mill 1.1.6
- uTest
- os-lib

Use UTF-8 for source and documentation.

## Repository Structure

- `mckey-lib/src/` — reusable library and site-specific solution infrastructure.
- `mckey-lib/test/src/` — reusable library tests.
- `aoc-app/src/` — Advent of Code solutions grouped by year and day.
- `ebc-app/src/` — Everybody Codes solutions grouped by event and quest (`e2024/q01/Quest01.scala`).
- `wks/src/mckey_lib/` — reusable library worksheets and experiments.
- `.agents/` — specialized agent instructions.
- `.codex/skills/` — repository-local Codex skills.
- `build.mill` — Mill build definition.
- `mill.bat` — Windows Mill launcher.

Generated output and IDE artifacts must stay out of git:

- `out/`
- `lib/`
- `.idea/`
- `*.iml`

## Build And Test

```powershell
.\mill.bat mckey-lib.test
.\mill.bat aoc-app.compile
.\mill.bat ebc-app.compile
```

Run Advent of Code entrypoints:

```powershell
.\mill.bat aoc-app.runMain year2025.main
.\mill.bat aoc-app.runMain year2026.main
.\mill.bat aoc-app.runMain year2025.day01.run
.\mill.bat aoc-app.runMain year2025.day02.run
.\mill.bat aoc-app.runMain year2025.day03.run
.\mill.bat aoc-app.runMain year2026.day00.run
```

Run Everybody Codes entrypoints:

```powershell
.\mill.bat ebc-app.runMain e2024.main
.\mill.bat ebc-app.runMain e2024.q01.run
.\mill.bat ebc-app.runMain e2024.q02.run3
```

Keep per-day entrypoints at package level:

```scala
package year2025.day04

@main def run(): Unit = Day04.runStandalone
```

## Puzzle Inputs

On Windows, Advent of Code inputs are stored outside the repository:

```text
d:\YandexDisk\Devs\AoC\AoCInput\<year>\day<DD>.txt
```

Example:

```text
d:\YandexDisk\Devs\AoC\AoCInput\2019\day06.txt
```

This root is configured by the AoC `Config.dataDir`. Never copy or commit puzzle
inputs into the repository.

On Windows, Everybody Codes inputs are stored outside the repository, one file per part:

```text
d:\YandexDisk\Devs\EBC\Input\everybody_codes_e<year>_q<quest>_p<part>.txt
```

Example:

```text
d:\YandexDisk\Devs\EBC\Input\everybody_codes_e2024_q01_p1.txt
```

This root is configured by the Everybody Codes `Config.dataDir`. `EBC_DATA_DIR` overrides it.
Never copy or commit these inputs into the repository.

Production AoC solution parsers should stay concise and assume valid puzzle input.
Keep malformed-input validation and exploratory parser checks only in the day's
worksheet under `wks/src/yearYYYY/`.

## IntelliJ IDEA

Open the repository root or `build.mill` as a Mill project, use JDK 21, and refresh
the Mill project after module changes.

Use these modules:

- `mckey-lib`
- `mckey-lib.test`
- `aoc-app`
- `ebc-app`
- `wks`

Do not commit `.idea/` or `*.iml`.

## Worksheets

Worksheets are prototypes rather than production tests.

- Store reusable library examples under `wks/src/mckey_lib/<package>/`.
- Name them `*Examples.sc`.
- Store Advent of Code worksheets under `wks/src/yearYYYY/`, keeping the day folder.
- Run them in IntelliJ with the `wks` module classpath.
- Do not commit generated worksheet output.
- Move reusable behavior into `mckey-lib/src` and cover it under
  `mckey-lib/test/src`.

Command-line examples:

```powershell
scala-cli run mckey-lib/src wks/src/mckey_lib/collection/NumericFoldsExamples.sc --scala 3.8.4 --server=false --dependency "org.scala-lang.modules::scala-parallel-collections:1.2.0"
scala-cli run mckey-lib/src wks/src/mckey_lib/parser/BasicParserExamples.sc --scala 3.8.4 --server=false --dependency "org.scala-lang.modules::scala-parallel-collections:1.2.0"
scala-cli run mckey-lib/src wks/src/mckey_lib/traverse/TSortExamples.sc --scala 3.8.4 --server=false --dependency "org.scala-lang.modules::scala-parallel-collections:1.2.0"
```

## Core Library Areas

- `mckey_lib.aoc_sol` — Advent of Code solution model, execution, input, and output.
- `mckey_lib.ebc_sol` — Everybody Codes solution model. A quest declares each available part, and each part has its own input file and `Input` type. `part2` and `part3` wait until their statements exist. `AutoParse` and timing metrics are shared with `aoc_sol`.
- `mckey_lib.parser` — parsing primitives and combinators.
- `mckey_lib.geometry.grid` — integer/grid geometry.
- `mckey_lib.geometry.math` — continuous geometry.
- `mckey_lib.graph` — graph models.
- `mckey_lib.traverse` — BFS, DFS, Dijkstra, A*, and topological sort.
- `mckey_lib.queue` — queue and priority queue helpers.
- `mckey_lib.collection` — collection extensions and folds.
- `mckey_lib.intervals` — interval and interval-set logic.
- `mckey_lib.memo` — memoization helpers.
- `mckey_lib.ops` — low-level extensions.
- `mckey_lib.grid` — dense and sparse grid helpers.
- `mckey_lib.search` — binary search and cycle detection.
- `mckey_lib.typeclasses` — local typeclasses and syntax.

## Development Conventions

- Prefer small, focused APIs suitable for puzzle solutions.
- Prefer pure functions and explicit return values in reusable code.
- Prefer `Option`, `Either`, or `Try` over `null`, `.get`, and unchecked exceptions
  when invalid input is plausible.
- Tightly scoped mutable state is acceptable in performance-sensitive algorithms.
- Avoid broad refactors when a targeted fix is sufficient.
- Cover public reusable helpers with focused edge-case tests.
- Use `camelCase` for values/methods and `PascalCase` for types.
- Prefer indentation-based Scala 3 syntax where practical.
- Explain non-obvious algorithmic choices rather than restating code.

## Testing Conventions

For reusable library changes:

- update tests under `mckey-lib/test/src`;
- include relevant edge cases;
- run `.\mill.bat mckey-lib.test`.

For Advent of Code solutions:

- keep samples near the solution using `TestCase`;
- keep verified real answers in `expected`;
- run the affected `aoc-app` entrypoint.

For Everybody Codes solutions:

- keep each part's samples on that part using `PartTest`;
- keep verified real answers in that part's `expected`;
- register the quest in the event `Year20xx.quests`;
- run the affected `ebc-app` entrypoint.

## Review Conventions

Use `.agents/scala-code-review-agent.md` for focused Scala review. Review correctness
and edge cases before performance, API, and maintainability.

## Agent Working Rules

- Read relevant source before changing it.
- Preserve unrelated user changes.
- Keep edits scoped to the current task.
- Prefer existing project style and helpers.
- Translate Russian text to English when editing its surrounding area.
- Use `rg` for search.
- Use `apply_patch` for manual edits.
- Run Mill checks when build or library behavior changes.
- Leave generated `out/` content ignored and uncommitted.
- When the user asks to "fix", "record", or commit completed work, record the
  same scoped changes in both Git and Pijul unless they explicitly name only one.
