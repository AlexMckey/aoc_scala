# `mckey_lib.ebc_sol`

Everybody Codes infrastructure: `Quest`, up to three parts, per-part input files, sample cases, expected answers, and runners.

A quest declares each part when its statement exists. `part2` and `part3` stay out of the run until then. Each declared part has its own `Input`, its own `Parse`, and its own file:

```text
everybody_codes_e2024_q01_p1.txt
everybody_codes_e2024_q01_p2.txt
everybody_codes_e2024_q01_p3.txt
```

The loader reads `{dataDir}/<file>`. On Windows the default `dataDir` is `d:/YandexDisk/Devs/EBC/Input/`. Override it with `EBC_DATA_DIR`. `EBC_DEBUG=true` rethrows exceptions from a part.

`AutoParse` and `timeAndMemory` / `PerformanceMetrics` come from `aoc_sol`. Loading, quest identity, and reports stay in this package. Each part is timed as parse, then solve. A missing file or a thrown solve fails only that part. A parse error does not call solve.

Shared helpers belong on the quest object, or in another file of the same package. A part that outgrows the quest file becomes an object in that package and is wired with `val part1 = Part1`. Declared parts stay one quest and one year-report row. They are not separate Mill projects, and they do not share one `Input` type.

`runAllParts` runs every declared part. `runPart(n)` runs part `n` only: its samples and its own input file. Put that entrypoint in the part's file. Asking for a part the quest does not declare fails before any file is read.

```scala
object Quest01 extends Year2024Quest(1, "Title"):
  def shared(ch: Char): Int = ...

  val part1 = new Part[List[Line]]:
    def solve(lines: List[Line]) = ...

  val part2 = new Part[String]:
    override def parse(input: String) = Right(input.stripLineEnd)
    def solve(text: String) = ...

  val part3 = new Part[List[Line]]:
    def solve(lines: List[Line]) = ...

@main def run(): Unit = Quest01.runAllParts
@main def run1(): Unit = Quest01.runPart(1)
```

A part object in its own file uses the same call. Name it `run1`, `run2`, or `run3`: the generated class then stays distinct from the part object `Part1` on Windows.

```scala
@main def run1(): Unit = Quest02.runPart(1)
```

There is no global `Parse[String]`. A part that consumes the whole file provides a local `given Parse[String]` or overrides `parse`. `List[Line]` is the list of physical lines.

Register the object in the event's `Year20xx.quests`. A quest report prints each declared part's parse time, solve time, and answer. The event report counts part tests, then a table with Part 1, Part 2, and Part 3. A column for an omitted part is `-`.
