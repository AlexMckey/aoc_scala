# Parse (`Parse[A]`)

Declarative parser used by `AoCSol[Input]`. If `Parse[Input]` exists, the
solution parses automatically. For a custom format, provide `given Parse[Input]`.

Production day parsers assume valid puzzle input. Keep malformed-input checks
in the day-local `.sc` worksheet.

```scala
import mckey_lib.parser.{Parse, Parsed, Word, Digits, Bits, fmt, given}
```

There is no `given Parse[String]`. Use [[Word]], [[Line]], or [[Rest]].

## Layers

| Layer | How | Role |
|---|---|---|
| **1** | type-driven givens + separator ladder | `List[Int]`, `List[(Int,Int)]`, … |
| **2** | `@fmt` + `derives Parse` | record templates `{field}` / `{field:spec}` |
| **3** | combinators | `sepBy`, `lines`, `blocks`, `many`, `opt` |
| **4** | domain givens next to the type | `Dir`, `Pos`, `Grid[Char]` |

Layers 1–2 desugar into Layer 3. Layer 4 is just more `given`s. The runtime is a
zero-copy [[Cursor]] window `[pos, lim)` into a newline-normalized origin.

## Result

```scala
type Parsed[A] = Either[ParseError, A]

summon[Parse[List[Int]]].parse("12\n14\n1969")  // Parsed[List[Int]]
```

A failed parse prints line/column, optional field path, the source line, and a caret:

```text
parse error at 2:3 (cnt): expected Int
xx blue
  ^
```

There is no public error hierarchy. `|` at the same offset merges two
“expected …” messages. First failure is enough.

Leaves restore the cursor when no token is present. That is enough for
`opt` / `many` / `|`. A token that started and then failed is committed:
alternatives are not tried.

## Newlines

Every parse path runs `Cursor.normalizeNewlines` once (`\r\n` / `\r` → `\n`).
Trailing newlines of a fragment are terminators, not empty elements — they are
stripped before the ladder and before splitting a field window.

## Whitespace

Chunks from `sepBy` / the ladder are **not** trimmed. Leaves skip their
own whitespace on success.

| Parser | Leading skip | Notes |
|---|---|---|
| `Int`, `Long`, `BigInt`, `Double`, `Boolean`, `Digits`, `Bits` | any whitespace | Restore on “no token” |
| `Word`, `Char`, `Dir` | space / tab only | Newline is a delimiter, not skipped |
| `Line` | none | Keeps edge spaces; consumes the terminator |
| `Rest`, `Grid[Char]` | none | Remaining window, untrimmed |
| `Unit` / `~` | any whitespace, zero or more | Always succeeds |
| Mixed literal `"Game "` | exact | |
| Pure-whitespace `@fmt` literal | one or more whitespace | A newline run requires at least that many LFs |
| `Sep.Ws` / `{field: }` / `{field:ws}` | splitter | Python `split()` |

## Layer 1 — type-driven

```scala
summon[Parse[List[Int]]].parse("12\n14\n1969")
summon[Parse[List[Int]]].parse("1,9,10,3")
summon[Parse[List[(Int, Int)]]].parse("3   4\n1  2")
summon[Parse[Grid[Char]]].parse(mazeText)
```

Separator ladder for `List[A]` / `Vector` / `Array` / `Set`:

```text
blank  ≻  nl  ≻  ","  ≻  ws
```

A trailing newline (AoC files always have one) is ignored when choosing the
separator, so `"1,2,3\n"` stays comma-separated.

`Parse.explainSeparator(input)` prints the selected separator and which
ladder candidates appear in the fragment. If an element fails after an
automatic choice, the error names the separator and hints at
`List[List[Int]]` / `List[(Int, Int)]` / `.sepBy`.

Use **Layer 1** when the whole file is one homogeneous collection.
Use **`@fmt`** as soon as the line has mixed literals or more than one collection.
Use **combinators** when you want a fixed separator and no guessing.

## Layer 2 — `@fmt` + `derives Parse`

```scala
@fmt("{from}-{to}")
case class IdRange(from: Long, to: Long) derives Parse
```

| Token | Meaning |
|------|---------|
| `{name}` | field; a collection uses the ladder on this window |
| `{name?}` | optional field; type must be `Option[…]` |
| `{name:spec}` | collection field with [[Sep]] |
| `~` | optional whitespace |
| `{{` / `}}` | literal braces |

A field name may appear once. Products with more than one field need `@fmt`.
A single-field case class may omit it (`{name}` is implied).

## Enums

`derives Parse` on an enum tries each case in declaration order from the same
cursor mark (full rewind). Overlapping prefixes work; this is not public `|`.

A product case needs `@fmt`. A singleton without `@fmt` matches its name
case-insensitively, or its first letter when those letters are unique among
the name-matching singletons. A singleton **with** `@fmt` parses the template
(literals only, no `{field}`) instead of the case name — so `do()` can be
`Enable`. Declare the enum at file or object scope (not inside a method):

```scala
enum Color derives Parse:
  case Red, Green, Blue

enum Cmd derives Parse:
  @fmt("toggle x={x}, y={y}")
  case Toggle(x: Int, y: Int)
  @fmt("turn on x={a}..{b}")
  case TurnOn(a: Int, b: Int)
  @fmt("do()")
  case Enable
  @fmt("don't()")
  case Disable
```

A zero-field product case (`case Ping()`) is treated like a singleton name
match. Prefer `case Ping`.

### Separator spec

| Spec | Meaning | Empty chunks |
|---|---|---|
| `,` `;` `->` … | exact string | keep (`"1,,2"` is an error) |
| ` ` or `ws` | Python `split()` | drop |
| `\n` or `nl` | newline | keep interior empties |
| `\n\n` or `blank` | blank line | keep interior empties |
| `lines` | newline + drop empty | drop |
| `blocks` | blank line + drop empty | drop |
| `glued` | `many` of the element, skipping whitespace | n/a |

`{field:}` (empty spec) is a compile error — write `:glued` for no separator.

```scala
@fmt("{dir}{count}")
case class Segment(dir: Dir, count: Int) derives Parse

@fmt("{maze}\n\n{path:glued}")
case class Input(maze: Grid[Char], path: Array[Dir]) derives Parse
```

`R8` is two glued scalar fields, not `:glued`. `:glued` is a collection of
one element type (`^>v<`, possibly with newlines).

## Layer 3 — combinators

`sepBy`, `sepBy1`, `lines`, `lines1`, `blocks`, `blocks1`, `many`, `many1`,
`opt`, `|`, `Parse.ints`, `Parse.longs`, `Parse.extract(regex)`,
`Parse.from` / `Parse.whole` / `Parse.total`, `Parse.lit`, `Parse.glued`.

```scala
summon[Parse[Int]].sepBy(",").parse("1, 2, 3")
Parse.extract[Int]("""-?\d+""".r).parse("x=-3 y=10")  // Right(List(-3, 10))
```

`Parse.total` is the escape hatch for a true whole-fragment function
(for example `L12` → `-12` in 2025/01).

## Layer 4 — domain types

Instances live next to the type, not in the macro:

- `Parse[Dir]` — one character `N/U/^`, `S/D/v`, `E/R/>`, `W/L/<`
- `Parse[Pos]` — `"3,4"`, `"3 4"`, `"3;4"`, `"(3,4)"`
- `Parse[Grid[Char]]` — remaining window as a rectangle; ragged rows are a `ParseError`

## Tokens

| Type | Meaning |
|------|---------|
| `Word` | `\S+` |
| `Line` | one physical line, interior spaces kept |
| `Rest` | remaining fragment |
| `Digits` | `"987"` → `List(9,8,7)` |
| `Bits` | `.#` / `10` → `List[Boolean]` |

A required literal before `{name?}` is still required. For a trailing optional
after a number or word, put `~` in front: `"{n}~{unit?}"` parses both `"5"` and
`"5 km"`.

## Custom parse in a day solution

Prefer `@fmt` + `derives Parse`. `Parse[Dir]` consumes one character, so glued
tokens like `R8` do not need `given` / `Parse.total`.

```scala
@fmt("{dir}{count}")
case class Segment(dir: Dir, count: Int) derives Parse

@fmt("{segments:,}")
case class Wire(segments: List[Segment]) derives Parse

@fmt("{a}\n{b}")
case class Input(a: Wire, b: Wire) derives Parse
```

## Legacy

The legacy fragment parser (`Parser` / `splitAs` / `matchedAs`) lives in
`mckey_lib.parser.readparse`. Day solutions use `Parse`.
