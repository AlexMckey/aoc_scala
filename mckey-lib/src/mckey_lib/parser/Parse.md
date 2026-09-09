# Parse (`Parse[A]`)

Declarative parser used by `AoCSol[Input]`. If `Parse[Input]` exists, the
solution parses automatically. For a custom format, provide `given Parse[Input]`.

Production day parsers assume valid puzzle input. Keep malformed-input checks
in the day-local `.sc` worksheet.

```scala
import mckey_lib.parser.{Parse, Parsed, Word, Digits, Bits, SelfDelimited, fmt, given}
```

There is no `given Parse[String]`. Use [[Word]], [[Line]], or [[Rest]].

## Layers

| Layer | How | Role |
|---|---|---|
| **1** | type-driven givens + separator ladder | `List[Int]`, `List[(Int,Int)]`, … |
| **2** | `@fmt` + `derives Parse` | record templates `{field}` / `{field:spec}` |
| **3** | combinators | `sepBy`, `lines`, `blocks`, `many`, `opt`, `attempt` |
| **4** | domain givens next to the type | `Dir`, `Pos`, `Grid[Char]` |

Layers 1–2 desugar into Layer 3. Layer 4 is just more `given`s. The runtime uses
zero-copy [[Cursor]] windows over newline-normalized input (`[pos, lim)` into
the origin). That is not allocation-free: newline normalization, tokens,
collections, and split bounds still allocate.

## Result

```scala
type Parsed[A] = Either[ParseError, A]

summon[Parse[List[Int]]].parse("12\n14\n1969")  // Parsed[List[Int]]
```

A failed parse prints line/column, optional field path, the source line, and a caret.
`ParseError` stores an absolute offset and the source; line, column, and snippet
are computed only when the error is shown. A detached `ParseError("…")` has no
source and prints `parse error: …`, not a fake `1:1`. `|` and enum keep the
error with the largest offset; equal offsets merge “expected …” messages into
a flat `expected one of: A | B | C` (nested `one of` is flattened). A semantic
error is not merged into that list. Enum commit follows the farthest cursor a
failing case actually left, which may be a different case than the best
diagnostic offset. `emap` attaches a detached
`ParseError("…")` to the start of the consumed token.

```text
parse error at 2:3 (cnt): expected Int
xx blue
  ^
```

There is no public error hierarchy. `|` at the same offset merges two
“expected …” messages. First failure is enough.

Leaves restore the cursor when no token is present. That is enough for
`opt` / `many` / `|`. A token that started and then failed is committed:
alternatives are not tried. Conversion failures after a token is recognized
(`Boolean` unknown word, `Int`/`Long` overflow) are committed — the cursor
stays past the token. Cursor position and commitment are separate:
`ParseError.committed` is the semantic flag; the cursor may still be restored.

`Char` is not a restoring leaf: a non-empty window always consumes one
character, so `.opt` / `|` cannot retreat from “the wrong letter”. Empty
input is the only empty failure.

`.sepBy1` / `.lines1` / `.blocks1` restore the mark when the collection is
empty, so they remain empty failures (same commit protocol as `.many1`).

Window-splitting combinators (`sepBy`, `lines`, `blocks`, Layer 1 lists)
split the whole window first, then parse independent ranges. If any element
fails, the outer cursor is restored to the start of the collection, but the
error is **committed** — the collection started. `|` / `.opt` will not treat
a malformed collection as absence. Wrap with `.attempt` to restore empty
failure (`list.attempt | other`, `list.attempt.opt`). `.cut` marks any
failure committed.

`{name?}` optional fields are not in `@fmt`. Use Layer-3 `.opt` / `Parse.opt`
when you need an optional parser. `attempt` / `cut` are Layer 3 only — they
are not `@fmt` tokens.

## Newlines

Every parse path runs `Cursor.normalizeNewlines` once (`\r\n` / `\r` → `\n`).
The same conversion is applied to `@fmt` templates at compile time, so a
Windows source file with CRLF multiline strings still matches LF-normalized
input.

Trailing newlines of a fragment are terminators, not empty elements — they are
stripped before the ladder and before splitting a field window.

`parse` allows leftover trailing newlines. `parseExact` means: after the parser
runs on **newline-normalized** input, the cursor window is empty. It is not a
byte-for-byte check of the original text, and it does not restore meaning to
newlines that a combinator already consumed as terminators.
`Parse[Int].parseExact("42\n")` fails; `Parse[List[Int]].parseExact("42\n")`
succeeds because Layer 1 eats the trailing LF.

## Whitespace

Leaves **do not** skip leading whitespace. Spacing in a template is exact.

| Token | Meaning |
|---|---|
| a space in the template | one required horizontal space |
| `~` | optional horizontal space (space / tab, not newline) |
| `~~` | literal `~` |
| a pure-whitespace literal (`\n`, two spaces, …) | exact match of those characters |
| `:hws` | collection split on a run of spaces / tabs |
| `:line` | newline separator, empty lines dropped |
| `:blocks` | blank-line separator, empty blocks dropped |
| `:glued` | no separator; repeat the element (newlines between items are skipped) |
| `:comma` | comma-separated chunks with optional spaces/tabs around every chunk, including the start and end of the collection |
| `,` `;` `->` … | exact separator; empty chunks are kept |
| `{xs:', '}` `{xs:", "}` `{xs:'\\n'}` `{xs:'}'}` | quoted exact separator (`'` or `"`; spaces preserved; `\\n` `\\t` `\\\\`; `\\r` is rejected; `{` / `}` must be quoted) |

There is no `~+`. Write a required space, and `~` after it if extra spaces may
follow (`" ~"`). There are no `\n` / `\n\n` template synonyms — put the actual
newline characters in the template (or in a quoted spec).

Do not use `:nl`, `:ws`, `:lines`, or `:blank`. Named specs are `:hws`, `:line`,
`:blocks`, `:glued`, `:comma`. `:blocks` is a **run** of two or more LFs; extra
blank lines are the separator, not empty elements, even with `Sep.Blank(false)`.
To keep empty lines or empty blocks, use an exact / quoted separator
(`{rows:'\n'}`, `{items:'\n\n'}`).

### Leaf parsers

| Parser | Leading skip | Notes |
|---|---|---|
| `Int`, `Long`, `BigInt`, `Double`, `Digits`, `Bits` | none | Self-delimited. Optional `+`/`-` on numbers (`+123`). Overflow is a committed failure. An incomplete Double exponent (`1e`, `1e+`) is not consumed. |
| `Boolean` | none | `true` / `false` as a whole word (stops on whitespace). Not self-delimited — `{flag},{n}` isolates to the comma. Unknown word is a committed failure. |
| `Word` | none | Reads until the first whitespace |
| `Char` | none | One any character; no rollback on a non-empty window |
| `Dir` | none | Current character only; unknown char is an empty failure |
| `Line` | none | Current physical line, terminator consumed. An empty window is `""`, not an error. |
| `Rest`, `Grid[Char]` | none | Remaining window, untrimmed |
| `~` / `Parse.softWs` | optional horizontal space | Always succeeds. There is no `given Parse[Unit]`. |
| Template literal | none | Exact, including whitespace as written |

### `@fmt` field windows

A collection **field** in a mixed `@fmt` must have an explicit `:spec` — the
Layer-1 ladder is not used to guess that field's separator. The **element**
type may still be Layer 1: `{updates:line}` as `List[Vector[Int]]` splits
lines explicitly, then each line is `Vector[Int]` (comma vs hws).

A single-field case class whose only field is a collection may omit `@fmt` —
that is Layer 1 on the whole fragment.

Bounded leaves parse in place. They are **not** sliced to the next literal
(`{from}-{to}` is `Int`, then `-`, then `Int`). A type is bounded when it has
[[SelfDelimited]] — numeric leaves, `Char`, `Digits`, `Bits`, `Dir`, `Pos`.
Presence of `Parse[A]` is not enough: `Boolean`, `Word`, derived word-matching
enums, and wrappers over `Word` isolate to the next literal (`{flag},{n}`,
`{color},{n}`, `{id}:{n}`). Self-delimited does not make adjacent fields
unambiguous when their tokens overlap: `{a}{b}` for two `Int`s compiles, but
`"12"` is one number; `{x}e{n}` with `Double` reads `1e2` as a single exponent
form. Derivation **warns** for known adjacent numeric pairs (`Int` / `Long` /
`BigInt` / `Double` / `Digits` / `Bits`). `{dir}{count}` is allowed without a
warning. There is no general ambiguity check for arbitrary user parsers.
Put a literal between overlapping numeric fields (`{a},{b}`). Custom leaves
that truly stop on their own opt in:

```scala
given SelfDelimited[HexId] = SelfDelimited.instance
```

Unbounded text (`Word`, `Rest`, `Line`, `Boolean`, `Grid`) and collection
fields still run until the next **non-empty** literal, because they have no
other terminator (`{parent}){child}`, `{maze}\n\n{path:glued}`). Field isolation
uses the **first exact occurrence** of that literal. An empty stop
(`takeUntilWindow("")`, `{xs:''}`, `Sep.Exact("")`) is an error — use `:glued`
for no separator.

The next template item after an unbounded field must be that literal. `~` or
another field is not a boundary (`{text}~:{n}` and `{left}{right}` for two
`Word`s are compile errors). A last unbounded field may consume the rest of
the window. A `Parse.total` / `Parse.whole` field consumes the rest of its
window — do not place it before a template literal.

`:hws` splits on spaces/tabs only, not newlines. Wrapped number lists need
`:line` (or Layer 1 on the whole fragment).

## Layer 1 — type-driven

```scala
summon[Parse[List[Int]]].parse("12\n14\n1969")
summon[Parse[List[Int]]].parse("1,9,10,3")
summon[Parse[List[(Int, Int)]]].parse("3   4\n1  2")
summon[Parse[List[Dir]]].parse("^>v<")
summon[Parse[Grid[Char]]].parse(mazeText)
```

Separator ladder for `List[A]` / `Vector` / `Array` / `Set`:

```text
blocks  ≻  line  ≻  ","  ≻  hws  ≻  glued
```

A trailing newline (AoC files always have one) is ignored when choosing the
separator, so `"1,2,3\n"` stays comma-separated. **All** trailing LFs are
stripped before the choice, so `"1\n2\n3\n\n"` is still `line`, not `blocks`.
`blocks` wins only when a real `\n\n` remains **after** that strip (typical
AoC `"a\n\nb\n"`). The edge `"1\n\n"` (one block plus a trailing blank)
becomes a single glued/line element.

The comma step trims optional spaces/tabs around each chunk, including the
start and end of the collection, so `"1, 2, 3"` and `"  1,2,3  "` still work
at Layer 1. Inside `@fmt`, `{vals:,}` is strict — write `{vals:comma}` for
the same padded CSV as Layer 1, or `{vals:', '}` when the comma must be
followed by exactly one space.

Packed input with no whitespace (`^>v<`) falls through to `glued`. Leftover
non-element characters after a glued Layer-1 list are an error (`"^>v<x"`).

`Parse[Set[A]]` is `List[A]` then `.toSet`: duplicates are dropped, not
rejected. Prefer `List[A]` at the parse boundary and convert in the day
unless the model is already a set (2024/05 `Set[Rule]`).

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
| `{name}` | field; a collection needs `:spec` |
| `{name:spec}` | collection field with [[Sep]] |
| `~` | optional horizontal whitespace |
| `~~` | literal `~` |
| `{{` / `}}` | literal braces |

A field name may appear once. Products with more than one field need `@fmt`.
A single-field case class may omit it (`{name}` is implied).

### Multiline templates

```scala
@fmt("""
  |Button A: X+{ax}, Y+{ay}
  |Button B: X+{bx}, Y+{by}
  |Prize: X={px}, Y={py}
""", margin = true)
case class Machine(...) derives Parse
```

Rules, applied at compile time:

1. `\r\n` / `\r` in the template become `\n`.
2. `stripMargin` runs only when `@fmt(..., margin = true)`. At least one line
   must then have optional whitespace followed by `|` (2024/13-style). Without
   `margin = true`, a leading `|` is a literal character of the template.
3. One leading newline and one trailing newline of the template are stripped,
   so the closing `"""` can sit on its own line.
4. Every remaining character is significant, including spaces.

### Separator spec

| Spec | Meaning | Empty chunks |
|---|---|---|
| `,` `;` `->` … | exact string | keep (`"1,,2"` is an error) |
| quoted `', '` `", "` `'\\n'` `'}'` | exact string (`'` or `"`); spaces kept; `\\n` `\\t` `\\\\` (`\\r` is rejected); braces must be inside the quotes | keep |
| `hws` | run of spaces / tabs | drop |
| `line` | newline, skip empty lines | drop |
| `blocks` | blank line, skip empty blocks | drop |
| `comma` | `,` with optional spaces/tabs around every chunk, including the collection edges | keep |
| `glued` | `many` of the element; skip newlines between items | n/a |

`{field:}` (empty spec) is a compile error — write `:glued` for no separator.
An empty quoted spec (`{xs:''}`) and `Sep.Exact("")` are the same error. In a
Scala `"""…"""` template, `'\n'` is the two characters backslash and `n` unless
you write a real newline; the spec language treats `\\n` `\\t` `\\\\` as
escapes (`\\r` is rejected because input newlines are already LF). A regular
`"…"` string already turns `"\\n"` into LF **before** the spec parser sees it,
so `{xs:'\n'}` in `"…"` is a quoted newline either way.

```scala
@fmt("{dir}{count}")
case class Segment(dir: Dir, count: Int) derives Parse

@fmt("{maze}\n\n{path:glued}")
case class Input(maze: Grid[Char], path: Array[Dir]) derives Parse
```

`R8` is two glued scalar fields, not `:glued`. `:glued` is a collection of
one element type (`^>v<`, possibly wrapped across lines).

## Enums

`derives Parse` on an enum tries each case in declaration order from the same
cursor mark (full rewind). This is not public `|`: a product case may consume
a shared prefix and then fail, and the next case still sees the start.
Diagnostic offset and commit are separate: the error with the largest offset
is kept, equal offsets are merged, and the cursor is restored to how far a
case actually consumed. A committed collection error keeps `committed = true`
even if the outer cursor was restored, so public `|` will not recover unless
the enum parser is wrapped in `.attempt`. `toggle x=12, y=oops` still reports
`expected Int` at `y`, not a generic `expected Toggle | TurnOn`. A complete
mismatch at the start still reports the case names. Three rules:

1. **Declaration order = try order.** Put the more specific case first.
2. **Singleton without `@fmt`** — exact case-insensitive match of the case name.
   First-letter shortcuts (`"N"` → `North`) are not used. The match is a
   whitespace word, so the enum is **not** [[SelfDelimited]] (`{color},{n}`
   isolates to the comma).
3. **Singleton with `@fmt`** — the template must consume at least one literal
   character (`@fmt("")` and `@fmt("~")` are compile errors). Fields are a
   compile error.

A compile-time warning is issued when one **all-literal singleton** case’s
leading literal is a prefix of a later one. Only those can succeed and hide
the longer case. Product cases rewind on failure (`"move from {a}"` vs
`"move {x}"`), so they are not warned:

```text
enum 'Cmd' — case 'Do' (@fmt("do ")) is a prefix of 'DoNot' (@fmt("do not "));
move 'DoNot' before 'Do', or parsing will never reach it
```

This is not an error — order is a feature — but it makes silent shadowing visible
at the declaration.

A product case needs `@fmt`. Declare the enum at file or object scope (not inside
a method):

```scala
enum Color derives Parse:
  case Red, Green, Blue          // "red" / "Red" / "RED" — not "R"

enum Dir derives Parse:
  @fmt("^") case North
  @fmt("v") case South
  @fmt(">") case East
  @fmt("<") case West

enum Cmd derives Parse:
  @fmt("toggle x={x}, y={y}")
  case Toggle(x: Int, y: Int)
  @fmt("turn on x={a}..{b}")
  case TurnOn(a: Int, b: Int)
  @fmt("don't()")
  case Disable
  @fmt("do()")
  case Enable
```

Zero-field product enum cases (`case Ping()`) are rejected; use `case Ping`.

Word directions (`forward` / `down` / `up`) are commands, not `Parse[Dir]`:

```scala
enum Cmd derives Parse:
  @fmt("forward {n}") case Forward(n: Int)
  @fmt("down {n}")    case Down(n: Int)
  @fmt("up {n}")      case Up(n: Int)
```

## Layer 3 — combinators

Everyday combinators: `sepBy` / `lines` / `blocks` / `glued` / `.words` /
`.csv` / `.opt` / `|` / `.attempt` / `.cut`, `flatMap` / `zip` / `thenKeep` /
`keepThen` / `between`, plus `Parse.int` / `Parse.long`, `Parse.ints`,
`Parse.longs`, `Parse.extract`, `Parse.regex`, `Parse.from` / `whole` /
`total`, `Parse.lit`.
`many` is the strict repeater (no skip between items); packed directions with
line wraps use `:glued` / `.glued`, not `Int.many`. `.words` is `Sep.Hws`
(not the [[Word]] token). `.csv` is `Sep.comma`.

```scala
Parse.int.sepBy(Sep.Exact(", ")).parse("1, 2, 3")
Parse.int.sepBy(Sep.Hws).parse("1  2")
Parse.int.sepBy(Sep.line).parse("1\n2")
Parse.int.words.lines.parse("1 2\n3 4")
Parse.lines(Parse.words(Parse.int)).parse("1 2\n3 4")
Parse.int.csv.parse("1, 2, 3")
Parse.extract[Int]("""-?\d+""".r).parse("x=-3 y=10")  // Right(List(-3, 10))
```

The typed `.sepBy(Sep)` form is the main API. The `String` overload is a
short form and matches `@fmt` (`","`, `"hws"`, `"line"`). A typo is not a
type error, the IDE cannot list named specs, and `"line"` is the same type
as `","`. A bare unknown name is **exact**, not a spec error (`sepBy("lin")`
splits on the letters `lin`). Only the rejected aliases (`nl` / `ws` /
`lines` / `blank`) and an empty spec fail in `Sep.parseSpec`. Spec is parsed
once when the combinator is built, not per element.

Prefer `.sepBy(Sep.Hws)` / `.sepBy(Sep.line)` / `.sepBy(Sep.blocks)` /
`.sepBy(Sep.comma)` / `.sepBy(Sep.Glued)` / `.sepBy(Sep.Exact("->"))` when
the separator is a named spec, or the short names `.words` / `.csv` /
`.glued` / `.lines` / `.blocks`. Put `dropEmpty` on the `Sep` value itself
(`Sep.Exact(",", dropEmpty = true)`); the typed `sepBy(sep, dropEmpty)`
overload is not provided, because `Hws` / `Glued` would ignore it. The
string overload `.sepBy(",", dropEmpty = true)` remains.

`Parse.total` is the escape hatch for a true whole-fragment function
(for example `L12` → `-12` in 2025/01).

`.opt` is Layer 3 only. There is no `given Parse[Option[A]]`.

`flatMap` (`A => Parse[B]`) is sequential continuation — not `emap`
(`A => Either[ParseError, B]` after the value is already parsed) and not
`validate` (`A => Either[String, B]`, positioned at the token start).
`emap` attaches a detached `ParseError("…")` to the token start the same
way `validate` does; a caller-positioned error is left unchanged. If
`flatMap`'s first parser succeeds and the continuation fails, the cursor
stays at that failure (committed). It enables for-comprehensions.
`zip` / `thenKeep` / `keepThen` / `between` are sugar on top; they insert
**no** whitespace (`zip` is not Layer-1 `Parse[(A, B)]`, which requires hspace).

```scala
val int = summon[Parse[Int]]
int.keepThen(Parse.lit(",")).zip(int).parse("3,4")           // Right((3, 4))
int.between(Parse.lit("("), Parse.lit(")")).parse("(7)")     // Right(7)
for x <- int; _ <- Parse.lit("-"); y <- int yield (x, y)
```

Prefer `@fmt` when the record has field names. Combinators are for Layer-3
glue a template cannot express.

`Parse.regex(pattern, expected)` is an anchored leaf: `Matcher.region` on the
cursor window and `lookingAt` at the current position. It does **not** search
the remainder (`extract` does that) and rejects a zero-width match with
`regex for X matched an empty string`. `Parse.extract` also rejects a
zero-width match (`extract regex matched an empty string`) — write `\\d+`,
not `\\d*`. Regex is not part of `@fmt` — wrap it in a domain `given` if a
field needs it. Add [[SelfDelimited]] if the regex leaf should sit next to
another field without a literal (`{id}{n}`).

`Parse.valueUntil(stop)` / `Parse.sepUntil(spec, stop)` isolate a fragment
up to `stop` and **consume the stop literal** even if the fragment parser
fails. That failure is committed: `|` will not try another format.

```scala
val hex = Parse.regex("[0-9a-fA-F]+".r, "hex")
hex.parse("dead")                         // Right("dead")
hex.parseFrom(Cursor("zzdead")).isLeft    // does not skip ahead to "dead"

case class HexId(value: String)
object HexId:
  given Parse[HexId] = Parse.regex("[0-9a-fA-F]+".r, "hex id").map(HexId(_))

@fmt("{id} {n}")
case class Node(id: HexId, n: Int) derives Parse

val wire = Parse.regex("x\\d{2}".r, "wire")           // x00
val turn = Parse.regex("[LR]\\d+".r, "turn")          // L12
  .validate: s =>
    s.tail.toIntOption
      .map(n => if s.head == 'L' then -n else n)
      .toRight("invalid turn")
```

## Layer 4 — domain types

Instances live next to the type, not in the macro:

- `Parse[Dir]` — one character `N/U/^`, `S/D/v`, `E/R/>`, `W/L/<` at the current
  position (no leading skip). [[SelfDelimited]], so `"{dir}{count}"` is `R8`.
- `Parse[Pos]` — `"3,4"`, `"3 4"`, `"3;4"`, `"(3,4)"`. [[SelfDelimited]].
- `Parse[Grid[Char]]` — remaining window as a rectangle; ragged rows are a `ParseError`. Not self-delimited.

Packed direction paths:

```scala
@fmt("{path:glued}")
case class Input(path: List[Dir]) derives Parse

summon[Parse[List[Dir]]].parse("^>v<")
```

## Tokens

| Type | Meaning |
|------|---------|
| `Boolean` | `true` / `false` (case-insensitive whole word, not self-delimited). An unknown word is a committed failure. Use `Bits` for `1`/`0`/`#`/`.`. |
| `Word` | `\S+` from the current character |
| `Line` | one physical line, interior spaces kept; empty window → empty line |
| `Rest` | remaining fragment |
| `Digits` | `"987"` → `List(9,8,7)` |
| `Bits` | `.#` / `10` → `List[Boolean]` |

There is no `Parse[String]`. A day's `type Input = List[String]` compiles
(via `AutoParse.missing`) and fails at runtime. Use `List[Line]`,
`derives Parse`, `given Parse[Input]`, or `override def parse`.

## Custom parse in a day solution

Prefer `@fmt` + `derives Parse`. `Parse[Dir]` consumes one character, so glued
tokens like `R8` do not need `given` / `Parse.total`.

A custom leaf is `Parse.from`. Scan with `charAt` / `peek` / `startsWith`, then
`advance` only when the token is accepted — that is the commit protocol.
`advance(n)` requires `0 <= n <= remaining` (it does not clamp). `peek` never
overflows. `charAt` is confined to the current window. `takeWordHere`,
`takeLine`, `takeRest`, `takeUntilWindow`, `expectLiteral`, and `error` are
the public cursor helpers. Do not skip leading whitespace in a leaf; put
spacing in the template (`~` / `Parse.softWs`). If the leaf should sit next
to another field without a literal, add
`given SelfDelimited[A] = SelfDelimited.instance`.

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
package `mckey_lib.parser.readparse` (sources under `mckey_lib/readparse/`).
Day solutions use `Parse`.
