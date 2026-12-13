# Mckey Puzzle Workspace

Scala 3 workspace for puzzle-site solutions and reusable algorithms.

The shared `mckey_lib` library is site-independent. Advent of Code integration lives in
`mckey_lib.aoc_sol`. Everybody Codes integration lives in `mckey_lib.ebc_sol`.

## Modules

- `mckey-lib` — reusable library, site adapters, and uTest suites.
- `aoc-app` — Advent of Code solutions.
- `ebc-app` — [Everybody Codes](https://everybody.codes) solutions. One quest has three parts, each with its own input file.
- `wks` — worksheets and experiments using `mckey-lib`.

## Import Bundles

Puzzle solutions can use short import bundles instead of the broad root
`mckey_lib.*` export. The bundles are facades only; implementation packages stay
under their specific names such as `mckey_lib.grid`, `mckey_lib.geometry.grid`,
and `mckey_lib.traverse`.

```scala
import mckey_lib.aoc.*
import mckey_lib.ebc.*
import mckey_lib.grids.*
import mckey_lib.algo.*
import mckey_lib.syntax.*
```

When a bundle contains givens and they are not available through companion
lookup, import them explicitly:

```scala
import mckey_lib.grids.given
```

- `mckey_lib.aoc` exports Advent of Code solution types, `Parse`,
  `Parse.given`, and `toRight`.
- `mckey_lib.ebc` exports Everybody Codes solution types, `Parse`, and
  `Parse.given`. A solution is a `Quest` with `part1`, `part2`, and `part3`.
  Each part has its own `Input`. Files are
  `everybody_codes_e{year}_q{quest}_p{part}.txt`.
- `mckey_lib.grids` exports grid geometry (`Pos`, `Dir`, `Box`, segments),
  dense/sparse grids (`Grid`, `CharGrid`, `MapGrid`), grid givens, and `Walker`.
- `mckey_lib.algo` exports graph/search/traversal helpers (`Graph`, `BFS`,
  `Dijkstra`, `AStar`, `TSort`, `BinarySearch`, `CycleOps`).
- `mckey_lib.syntax` exports extension methods and collection helpers
  (`sumMap`, `allPairs`, `middle`, numeric/string/tuple/either ops, `pipe`,
  `|>`).
- `mckey_lib.maths` exports numeric and continuous-geometry helpers
  (`Rational`, `BigMod`, intervals, `Point`, `Line`, `Ray`, `Intersection`).

## Build

```powershell
.\mill.bat mckey-lib.test
.\mill.bat aoc-app.compile
.\mill.bat ebc-app.compile
.\mill.bat aoc-app.runMain year2025.main
.\mill.bat aoc-app.runMain year2026.main
.\mill.bat ebc-app.runMain e2024.main
.\mill.bat ebc-app.runMain e2024.q01.run
.\mill.bat ebc-app.runMain e2024.q02.run3
```

Run one Advent of Code day:

```powershell
.\mill.bat aoc-app.runMain year2025.day01.run
.\mill.bat aoc-app.runMain year2025.day02.run
.\mill.bat aoc-app.runMain year2025.day03.run
.\mill.bat aoc-app.runMain year2026.day00.run
```

New day modules should expose a package-level entrypoint:

```scala
package year2025.day04

@main def run(): Unit = Day04.runStandalone
```

Everybody Codes inputs live outside the repository. On Windows the default directory is:

```text
d:\YandexDisk\Devs\EBC\Input\everybody_codes_e2024_q01_p1.txt
```

Override it with `EBC_DATA_DIR`. One quest is one object in `e2024/qNN`. Declare each part when its statement exists:

```scala
package e2024.q01

object Quest01 extends Year2024Quest(1, "Title"):
  val part1 = new Part[List[Line]]:
    def solve(lines: List[Line]) = ...
  val part2 = new Part[List[Line]]:
    def solve(lines: List[Line]) = ...
  val part3 = new Part[List[Line]]:
    def solve(lines: List[Line]) = ...

@main def run(): Unit = Quest01.runAllParts
```

Register that object in `e2024.Year2024.quests`. A part that needs a different input type uses its own `Part[Input]`. Shared helpers stay on `Quest01` or in another file of package `e2024.q01`.

## IntelliJ IDEA

Open the repository root or `build.mill` as a Mill project, use JDK 21, and refresh
the Mill import after module changes.

Imported modules:

- `mckey-lib`
- `mckey-lib.test`
- `aoc-app`
- `ebc-app`
- `wks`

## Worksheets

Reusable library examples are grouped under `wks/src/mckey_lib/<package>/` and use
the `wks` module classpath.

Command-line execution uses Scala CLI directly:

```powershell
scala-cli run mckey-lib/src wks/src/mckey_lib/traverse/BFSExamples.sc --scala 3.8.4 --server=false --dependency "org.scala-lang.modules::scala-parallel-collections:1.2.0"
scala-cli run mckey-lib/src wks/src/mckey_lib/parser/BasicParserExamples.sc --scala 3.8.4 --server=false --dependency "org.scala-lang.modules::scala-parallel-collections:1.2.0"
```

## Scala CLI Alternative

```powershell
scala-cli test mckey-lib/src mckey-lib/test/src
scala-cli run mckey-lib/src aoc-app/src --main-class year2025.main
```
