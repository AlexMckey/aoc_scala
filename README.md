# Mckey Puzzle Workspace

Scala 3 workspace for puzzle-site solutions and reusable algorithms.

The shared `mckey_lib` library is site-independent. Advent of Code integration lives in
`mckey_lib.aoc_sol`; Everybody Codes integration can live beside it in
`mckey_lib.ebc_sol`.

## Modules

- `mckey-lib` — reusable library, site adapters, and uTest suites.
- `aoc-app` — Advent of Code solutions.
- `wks` — worksheets and experiments using `mckey-lib`.

An `ebc-app` module can be added when Everybody Codes solutions are introduced.

## Import Bundles

Puzzle solutions can use short import bundles instead of the broad root
`mckey_lib.*` export. The bundles are facades only; implementation packages stay
under their specific names such as `mckey_lib.grid`, `mckey_lib.geometry.grid`,
and `mckey_lib.traverse`.

```scala
import mckey_lib.aoc.*
import mckey_lib.grids.*
import mckey_lib.algo.*
import mckey_lib.syntax.*
```

When a bundle contains givens and they are not available through companion
lookup, import them explicitly:

```scala
import mckey_lib.grids.given
```

- `mckey_lib.aoc` exports Advent of Code solution types, `Parser`,
  `Parser.given`, parser errors, and `toRight`.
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
.\mill.bat aoc-app.runMain year2025.main
.\mill.bat aoc-app.runMain year2026.main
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

## IntelliJ IDEA

Open the repository root or `build.mill` as a Mill project, use JDK 21, and refresh
the Mill import after module changes.

Imported modules:

- `mckey-lib`
- `mckey-lib.test`
- `aoc-app`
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
