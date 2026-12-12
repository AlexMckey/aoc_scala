---
name: migrate-aoc-solution
description: Migrate an Advent of Code solution from this repository's legacy Puzzle/Read format or intermediate CompleteSolution/Read format to the current Scala 3 AoCSol/Parser API. Use when a user names an old AoC year and day to port, review, optimize, test, register, validate on real input, add expected answers, or create an alternative implementation with SolId.altId.
---

# Migrate AoC Solution

Migrate one named year/day at a time. Preserve observable behavior before improving the algorithm, then validate samples and real answers against independent evidence.

Read [references/current-interfaces.md](references/current-interfaces.md) before editing. Read the root `AGENTS.md` and `.agents/scala-code-review-agent.md` when present.

## Required Input

Require the year and day. Accept an optional source path, variant, and requested strategy.

If year or day is missing and cannot be inferred unambiguously, ask for it before modifying files.

## Workflow

### 1. Discover and classify

Locate the source with `rg --files` and inspect all directly related files:

- the old day solution and worksheet;
- its year base class and runner;
- shared helpers such as Intcode, graph, geometry, or parser utilities;
- an existing current-format solution with a similar input shape;
- the current `AoCSol`, `SolId`, `Parser`, runner, and result APIs.

Classify the source:

- **Legacy**: extends `Puzzle` or `DayOfYYYY`, uses `Read`, and returns raw `Result`;
- **Intermediate**: extends `CompleteSolution`, declares `DataType`, and uses `Read`;
- **Current-like**: already uses `AoCSol` and `Parser` but needs cleanup, registration, tests, or optimization.

Treat archived `old_sol/newYYYY` code as an intermediate snapshot, not as the authoritative target API.

### 2. Establish a baseline

Before editing, record:

- title, input type, part 1 and part 2 behavior;
- sample inputs and expected sample answers;
- real answers from existing `expected`, end-of-file comments, or previous output;
- known limitations, debug output, partial implementations, and unchecked failures;
- shared dependencies that must be migrated first or reused from `mckey_lib`.

When practical, run the old implementation or reproduce its result before changing the algorithm. Do not silently treat a newly produced answer as correct.

### 3. Review the old code

Review correctness first, then performance and clarity. Tie findings to concrete files or code blocks.

Check:

- incomplete pattern matches, `.get`, unsafe `head`/`tail`, raw `toInt`, and unchecked exceptions;
- empty input, negative values, duplicates, boundaries, unreachable nodes, and parse failures;
- repeated parsing or computation between parts;
- avoidable quadratic work, materialized combinations, unnecessary sorting, and excessive allocation;
- leaked mutable state, nondeterminism, debug `println`, and misleading names;
- opportunities to reuse current `mckey_lib` parser, graph, search, geometry, interval, grid, memo, or collection helpers.
- explicitly inspect `mckey_lib.collection`, `mckey_lib.ops`, and
  `mckey_lib.typeclasses` for existing extensions, folds, syntax, and
  abstractions that can replace solution-local helpers or boilerplate; prefer
  them when they make the migrated solution simpler and clearer, but do not
  force library usage when the direct puzzle-specific code is easier to read.

Summarize findings and select one migration strategy:

- **Minimal**: retain the algorithm and make focused corrections;
- **Replace**: replace an incorrect or unsuitable algorithm when retaining it has no value;
- **Alternative**: preserve the primary implementation and add a separately registered variant with a descriptive non-empty `SolId.altId`.

Do not mix a broad algorithm rewrite into the first mechanical port unless correctness requires it.

### 3a. Reuse library checkpoint

Before proposing or editing solution code, explicitly check whether the
solution can reuse existing `mckey_lib` APIs instead of solution-local helpers.
This is a required checkpoint, not an optional cleanup pass.

Inspect the relevant library packages with `rg` and direct reads:

- always inspect `mckey_lib.collection`, especially map builders, numeric folds,
  grouping/counting helpers, iterator helpers, and shape-preserving operations;
- inspect `mckey_lib.ops` and `mckey_lib.typeclasses` for syntax that removes
  local boilerplate without hiding puzzle logic;
- inspect domain packages that match the puzzle shape, such as parser, grid,
  geometry, graph, traverse, queue, search, intervals, and memo.

Record the checkpoint before asking for approval:

- **Reused**: helpers/classes that will replace old or local code;
- **Considered but not used**: plausible helpers rejected because the direct
  puzzle-specific code is clearer, safer, or more efficient;
- **New helper needed**: only when repeated logic genuinely belongs in
  `mckey_lib`; if so, treat it as shared-library scope and add focused tests.

After implementation, repeat the checkpoint once against the final code. If a
better reuse opportunity appears, apply it when it stays within the approved
strategy; otherwise stop and request approval for the broader change.

### 4. Propose and wait for approval

Before editing any solution, parser, test, registration, or supporting library
code, present a concise proposal and wait for explicit user approval.

Show only meaningful solution-code changes:

- **Parsing**: include a short old-to-new code fragment and explain the chosen
  `Parser` composition;
- **Main solution**: include a short code fragment or pseudocode showing
  algorithm, correctness, clarity, or performance changes;
- **Alternative**: state whether `SolId.altId` is needed and why.

Do not include tests, `expected`, entrypoints, year registration, or other
mechanical interface work in this approval summary.

Before approval, only perform read-only work: inspect files, review code,
compare interfaces, inspect input shape without exposing puzzle input, and run
existing code when practical. Do not modify files, generate implementation
artifacts, or silently proceed after presenting the proposal.

Treat approval as scoped to the presented proposal. If implementation reveals
a materially different parser design, algorithm, alternative solution, or
shared-library change, stop and request approval again before making it.

### 5. Port the current solution contract

Create or update `aoc-app/src/yearYYYY/dayDD/DayDD.scala`:

- use a package-level `type Input` when it improves readability;
- provide a `given Parser[Input]`;
- extend `YearYYYYDay[Input](day, title, alt)` or `AoCSol[Input]`;
- return `EResult` from `part1` and `part2`;
- add `tests` and `expected`;
- expose `@main def run(): Unit = DayDD.runStandalone`.

Reuse a correct existing `YearYYYY.scala`. If it is missing, create the typed year base and runner following a current year. Verify the package, object name, `YEAR`, imports, main entrypoint, and registered solutions instead of copying them blindly.

Register every primary and alternative solution in `YearYYYY.solutions`. Keep registration order predictable by day and variant.

### 6. Port the parser

Prefer parser composition over overriding `AoCSol.parse`.

Keep production solution parsers concise. Do not add extra validation branches,
custom parser errors, or defensive error messages to the main solution when the
puzzle input shape and parser combinators already constrain the data enough.
Put exploratory parser checks and stricter validation experiments in the
day worksheet under `wks/src/yearYYYY/` instead.

Try, in order:

1. primitive `Parser` givens;
2. `Parser.lines` or `Parser.blocks`;
3. `Parser.splitSeq`, `splitAs`, or `matchedAs`;
4. `Parser.ints`, `longs`, or `matchedSeq`;
5. `map` over a composed parser;
6. a small custom `Parser[A]` for one domain token;
7. `override def parse` only when the input has context-sensitive structure that the parser API cannot express clearly.

Return `Left(ParserError(...))` for plausible invalid input. Avoid parsers that throw through raw numeric conversion, unsafe indexing, or incomplete matching. Add at least one focused parser-failure check when custom parsing is non-trivial.

### 7. Preserve behavior first

Compile and run sample tests after the interface/parser port but before optional optimization. Resolve migration errors while the old algorithm is still recognizable.

Only then apply approved improvements. For a substantial alternative:

- create a separate package or object;
- share only stable domain types and parsers when that reduces duplication;
- set a concise descriptive `altId`;
- run the same samples and real input for both variants;
- compare answers and, when relevant, timing/allocation output.

### 8. Add and verify tests

Add official samples as `TestCase` values. Restore useful samples that were commented out only after confirming their expected values.

Add focused regression cases for review findings, especially:

- empty or minimal input;
- negative and boundary values;
- duplicates;
- malformed tokens;
- unreachable graph states;
- cases that distinguish the old and improved algorithms.

Do not invent expected sample values without deriving or independently verifying them.

### 9. Migrate the worksheet

When the legacy day contains a `.sc` worksheet, migrate it alongside the
solution to:

```text
wks/src/yearYYYY/dayDD/dayDD.sc
```

Preserve useful experiments, sample data, parser exploration, and algorithm
checks. Remove obsolete legacy imports and update examples to current
`mckey_lib` APIs. Keep the worksheet concise and exploratory; do not duplicate
the solution runner, registration, `expected`, or production tests.

Use only embedded sample/test data in the worksheet. Do not load real puzzle
inputs, access `Config.dataDir`, download input, or invoke standalone/year
runners from a worksheet.

Treat worksheet changes as part of the approval proposal. Before editing,
briefly state which experiments will be retained, removed, or replaced.

Mill does not validate these worksheets. Compile the migrated worksheet
explicitly with Scala CLI:

```powershell
scala-cli compile mckey-lib/src aoc-app/src wks/src/yearYYYY/dayDD/dayDD.sc --scala 3.8.4 --server=false --dependency "org.scala-lang.modules::scala-parallel-collections:1.2.0"
```

On this repository, always pass a workspace under ignored build output so
Scala CLI never writes `.scala-build` under `mckey-lib/src`, `aoc-app/src`, or
`wks/src` where Mill would later compile generated worksheet code:

```powershell
scala-cli compile --workspace out/scala-cli-yearYYYY-dayDD mckey-lib/src aoc-app/src wks/src/yearYYYY/dayDD/dayDD.sc --scala 3.8.4 --server=false --dependency "org.scala-lang.modules::scala-parallel-collections:1.2.0"
```

If the worksheet intentionally imports production day types, include the
required production source files in the Scala CLI command. Do not report the
migration complete while the worksheet has compilation errors.

### 10. Validate real input and expected answers

On Windows, load real inputs from the external input root:

```text
d:\YandexDisk\Devs\AoC\AoCInput\
```

Use the layout `d:\YandexDisk\Devs\AoC\AoCInput\<year>\day<DD>.txt`; for example, year 2019 day 6 uses `d:\YandexDisk\Devs\AoC\AoCInput\2019\day06.txt`. This is the path configured by `Config.dataDir`. Do not copy input files into the repository or commit them.

Run the day entrypoint:

```powershell
.\mill.bat aoc-app.runMain yearYYYY.dayDD.run
```

Verify real answers using at least one source independent of the just-migrated execution:

- answers recorded in the old source comments;
- an existing `expected`;
- a successful run of the old implementation;
- a second algorithm or alternative implementation;
- a user-confirmed known answer.

If evidence is absent, report the produced values as candidates and do not encode them as trusted `expected` values without user confirmation.

Add missing `expected` only after verification. Use `None` for an unsolved or unverified part.

### 11. Run final checks

Run checks proportional to the change:

```powershell
.\mill.bat aoc-app.compile
.\mill.bat aoc-app.runMain yearYYYY.dayDD.run
```

Run `.\mill.bat mckey-lib.test` only when the migration changed `mckey-lib/src`,
`mckey-lib/test`, shared parser/geometry/collection APIs, or build behavior. Do
not run it for a day-only `aoc-app/src/yearYYYY/dayDD` migration unless there is
a specific library risk to validate.

When a legacy worksheet existed, also run its Scala CLI compilation command
from the worksheet migration step.

Also run the year entrypoint when creating or changing its runner:

```powershell
.\mill.bat aoc-app.runMain yearYYYY.main
```

After the final successful standalone run, append its concise plain-text output
as line comments at the end of each migrated primary or alternative solution
file, following the existing `old_sol` style. Include:

- the solution heading, including `altId` for alternatives;
- sample test names and successful part results;
- the real-data heading;
- parse, part 1, and part 2 timing/memory lines with their verified results.

Strip ANSI escape sequences and omit unrelated Mill build output. Refresh this
comment after later changes that materially affect results or performance; do
not present stale measurements as current.

Inspect `git diff` and `git status`. Confirm:

- no unrelated user changes were reverted;
- no generated `out/`, worksheet output, IDE files, or legacy scratch files were added;
- the final solution has passed the reuse library checkpoint, with special
  attention to `mckey_lib.collection`;
- all edited Russian source text, comments, documentation, and user-facing strings in the touched area were translated to English;
- primary and alternative solutions are correctly registered;
- tests and real answers succeed.

### 12. Finish

Report:

- source format and migration strategy;
- files changed;
- review findings that were fixed or deliberately deferred;
- library reuse checkpoint results, especially which `mckey_lib.collection`
  helpers were reused or deliberately not used;
- parser approach;
- sample, compile, worksheet-compile, library-test, real-input, and year-runner results;
- how real answers were independently verified;
- any remaining risks.

Include a concise **Code changes** summary with exactly these concerns:

- **Parsing**: show the essential old-to-new parser change and explain why the selected `Parser` combinators or custom parser fit the input;
- **Main solution**: show the essential algorithm or implementation changes, including correctness, clarity, or performance improvements;
- **Alternative**: state that no alternative solution was created when the primary algorithm only received focused improvements. If an alternative with `SolId.altId` was created, explain which substantial algorithmic, performance, or clarity difference justified it.

Keep this summary focused on meaningful solution-code changes. Do not include tests, `expected`, entrypoints, year runner creation, or solution registration in the **Code changes** summary. Report their validation status elsewhere only when useful.

Create a focused commit only when the user requested committing/fixation or clearly requested the complete repository workflow. Otherwise leave a validated diff ready for review.

## Stop Conditions

Stop and ask for direction when:

- the requested year/day maps to multiple plausible sources;
- migration requires choosing between incompatible interpretations of the puzzle;
- real input is unavailable and cannot be loaded safely;
- expected answers conflict between independent sources;
- a shared dependency migration would materially expand scope beyond the named solution.

Do not mark the migration complete when compilation succeeds but samples or verified real answers fail.
