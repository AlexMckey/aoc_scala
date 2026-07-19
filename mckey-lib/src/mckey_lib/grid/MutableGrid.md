# MutableGrid / GridBuilder (proposal — not implemented)

Design notes for a future mutable grid layer. **Do not implement until a real day
needs it** (typically multi-pass / cellular-automata style work where
`Grid.updated` allocation cost shows up).

Related today:

- dense immutable: `Grid` / `CharGrid`
- sparse immutable: `MapGrid`
- construction: `Grid.tabulate`, `Grid.fromRows`, `MapGrid.fromMap`, `CharGrid.fromString`

Inspiration: external `GridBuilder` in aocscala (`fillRect`, `+=`, `result()` with
Dense/Sparse/Bit choice).

---

## When is this actually needed?

| Scenario | Enough today? | Mutable layer? |
|----------|---------------|----------------|
| Parse a fixed maze once | `CharGrid.fromString` | no |
| Build sparse map from a loop | `mutable.Map` + `MapGrid.fromMap` | optional sugar |
| One-shot bulk paint of a rectangle | 5-line loop + `fromMap` | optional sugar |
| Cellular automata / multi-step in-place (large grid × many ticks) | painful (`updated` copies) | **yes** |
| Draw lines/rects then freeze once | map builder is fine | optional sugar |

**Rule of thumb:** implement only after **two** days clearly hurt without it.
Until then prefer `Map` / `Array` locally inside the day.

---

## Two complementary APIs

### 1. `GridBuilder[A]` — construction sugar → freeze

Like aocscala’s builder: accumulate cells, then produce immutable `Grid` or
`MapGrid`. Not for multi-step simulation.

### 2. `MutableGrid[A]` — runtime in-place grid

Dense `Array`-backed storage, mutators, optional `freeze` snapshot to `Grid`.
This is the piece that actually buys performance for CA-style days.

You can have either or both; they solve different problems.

---

## Proposed interfaces

### `GridBuilder[A]`

```scala
package mckey_lib.grid

import mckey_lib.geometry.grid.{Box, Pos}

/** Mutable construction helper. Prefer for one-shot assembly, then [[result]]. */
final class GridBuilder[A] private (
    private val cells: scala.collection.mutable.Map[Pos, A],
    // optional: sizeHint, forceDense/forceSparse — later
):
  def +=(pos: Pos, value: A): this.type
  def +=(entry: (Pos, A)): this.type
  def ++=(entries: IterableOnce[(Pos, A)]): this.type
  def -=(pos: Pos): this.type

  def update(pos: Pos, value: A): Unit   // same as +=
  def get(pos: Pos): Option[A]
  def contains(pos: Pos): Boolean
  def size: Int
  def clear(): this.type

  /** Inclusive axis-aligned fill. */
  def fillRect(min: Pos, max: Pos, value: A): this.type
  def fillBox(box: Box, value: A): this.type

  /** Lattice line (GCD step or Bresenham — pick one and document). */
  def fillLine(from: Pos, to: Pos, value: A): this.type

  /** Char convenience (only when A =:= Char). */
  def addRow(y: Int, row: String)(using A =:= Char): this.type
  def addRow(start: Pos, row: String)(using A =:= Char): this.type

  def mapInPlace(f: A => A): this.type
  def filterInPlace(p: (Pos, A) => Boolean): this.type

  /** Sparse result (default). */
  def resultSparse(): MapGrid[A]

  /** Dense result; missing cells filled with `default`. */
  def resultDense(default: A): Grid[A]

  /** Auto: sparse if density low, else dense with inferred default — optional. */
  def result(): MapGrid[A] | Grid[A]   // or always MapGrid for simplicity

object GridBuilder:
  def apply[A](): GridBuilder[A]
  def apply[A](initial: Map[Pos, A]): GridBuilder[A]
  def fromString(input: String, emptyChar: Char = ' '): GridBuilder[Char]
  def fill[A](min: Pos, max: Pos, value: A): GridBuilder[A]
  def fillBox[A](box: Box, value: A): GridBuilder[A]
```

### `MutableGrid[A]`

```scala
package mckey_lib.grid

import mckey_lib.geometry.grid.{Box, Dir, Pos}
import scala.reflect.ClassTag

/** Dense mutable grid with origin at Pos.Zero (same layout model as [[Grid]]). */
final class MutableGrid[A] private (
    val width: Int,
    val height: Int,
    private val cells: Array[A]
)(using ClassTag[A]):
  def dimensions: Pos
  def bounds: Box
  def inBounds(pos: Pos): Boolean
  def contains(pos: Pos): Boolean = inBounds(pos)

  def apply(pos: Pos): A
  def update(pos: Pos, value: A): Unit
  def get(pos: Pos): Option[A]
  def getOrElse(pos: Pos, default: => A): A

  def fill(value: A): this.type
  def fillRect(min: Pos, max: Pos, value: A): this.type
  def fillBox(box: Box, value: A): this.type
  def fillLine(from: Pos, to: Pos, value: A): this.type

  /** Optional: stamp another grid / pattern at offset. */
  def stamp(at: Pos, other: Grid[A]): this.type

  def mapInPlace(f: A => A): this.type
  def mapInPlacePos(f: (Pos, A) => A): this.type

  def cloneGrid: MutableGrid[A]
  def freeze: Grid[A]                 // immutable snapshot
  def freezeChar(using A =:= Char): CharGrid

object MutableGrid:
  def fill[A: ClassTag](width: Int, height: Int, value: A): MutableGrid[A]
  def tabulate[A: ClassTag](width: Int, height: Int)(f: Pos => A): MutableGrid[A]
  def from[A: ClassTag](grid: Grid[A]): MutableGrid[A]
```

Notes:

- Keep **y-down** / origin conventions identical to `Grid`.
- `ClassTag` is required for `Array[A]`.
- Do **not** start with BitGrid / auto Dense-vs-Sparse magic unless a day needs it.
- Drawing helpers (`fillLine`, `fillRect`) belong on both builder and mutable grid.

---

## Usage examples (target ergonomics)

### Build a sparse map once

```scala
import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.GridBuilder

val walls = GridBuilder[Char]()
  .fillRect(Pos(0, 0), Pos(10, 0), '#')
  .fillRect(Pos(0, 0), Pos(0, 10), '#')
  .+=(Pos(5, 5), 'S')
  .resultSparse()

// equivalent today without builder:
// val m = scala.collection.mutable.Map.empty[Pos, Char]
// ... m(pos) = '#'
// MapGrid.fromMap(m.toMap)
```

### Char rows → dense grid

```scala
val g = GridBuilder.fromString(
  """
    |S..
    |.#.
    |..E
  """.stripMargin.trim
).resultDense(default = '.')
```

### Multi-step simulation (why MutableGrid exists)

```scala
import mckey_lib.geometry.grid.{Dirs, Pos}
import mckey_lib.grid.MutableGrid

val g = MutableGrid.fill(width = 100, height = 100, value = '.')
g(Pos(50, 50)) = '#'
g.fillLine(Pos(0, 0), Pos(99, 99), '*')

// double-buffer CA style
var cur = g
var nxt = cur.cloneGrid
for _ <- 1 to 1000 do
  for y <- 0 until cur.height; x <- 0 until cur.width do
    val p = Pos(x, y)
    val live = Dirs.Axis.count(d => cur.getOrElse(p + d, '.') == '#')
    nxt(p) = if live == 3 then '#' else cur(p)
  val tmp = cur; cur = nxt; nxt = tmp

val snapshot = cur.freeze   // Grid[Char] for BFS / rendering
```

### Compare with current library (no new types)

```scala
// One-shot rectangle on sparse map — already fine
val cells =
  (for y <- 0 to 10; x <- 0 to 10 yield Pos(x, y) -> '#')
    .toMap
val grid = MapGrid.fromMap(cells)

// Multi-step with immutable Grid — works, allocates every update
var g = Grid.fill(100, 100, '.')
g = g.updated(Pos(1, 1), '#')   // full Vector copy
```

---

## Implementation order (if/when)

1. `MutableGrid` dense + `freeze` + `fill`/`fillRect` (real performance win).
2. `fillLine` (Bresenham or lattice — match `Pos` helpers).
3. `GridBuilder` as thin wrapper over `mutable.Map` if day code still feels noisy.
4. Skip BitGrid / auto type selection until there is a concrete need.

---

## Decision

**Status:** proposal only — **not implemented**.

Default stack remains immutable `Grid` / `MapGrid` / `CharGrid`. Revisit this file
when a day profile shows allocation pressure on grid updates.
