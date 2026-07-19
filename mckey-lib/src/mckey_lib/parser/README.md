# Parser README

Кратко: парсеры строк и блоков для AoC, с комбинаторами, выводом парсеров для case class и сообщениями об ошибках с путём.

`mckey_lib.parser` is a small parser toolkit for puzzle inputs. It favors
short solution code, explicit `Either` errors, and useful failure paths over a
large parsing framework.

## Imports

```scala
import mckey_lib.parser.{Parser, ParserError, Parsed}
import Parser.{*, given}
```

Most APIs are available on `Parser`, and primitive parsers are provided as
givens.

## Result Model

Every parser returns:

```scala
type Parsed[A] = Either[ParserError, A]
```

`ParserError` contains:

- `msg`: the local parse failure;
- `path`: an optional nested path such as `Line[3].y`.

For Advent of Code integration, import the adapter from `aoc_sol`:

```scala
import mckey_lib.aoc_sol.toEResult

val parsed: Either[mckey_lib.aoc_sol.AOCError, List[Int]] =
  Parser.lines[Int].parse(input).toEResult
```

## Primitive Parsers

Built-in givens exist for common scalar values:

```scala
summon[Parser[Int]].parse(" 42 ")       // Right(42)
summon[Parser[Long]].parse("-1000")     // Right(-1000L)
summon[Parser[Double]].parse("3.14")    // Right(3.14)
summon[Parser[String]].parse(" x ")     // Right(" x ")
summon[Parser[Boolean]].parse("1")      // Right(true)
summon[Parser[BigInt]].parse("999999")  // Right(BigInt(999999))
```

Structural parsers preserve text. Apply whitespace normalization explicitly:

```scala
summon[Parser[String]].trimmed.parse(" x ") // Right("x")
```

`Parser[Char]` is strict and accepts exactly one character after `trim`:

```scala
summon[Parser[Char]].parse("x")   // Right('x')
summon[Parser[Char]].parse("xx")  // Left(Error: 'xx' is not Char)
```

Use `Parser.charHead` when the intended behavior is to take the first character:

```scala
Parser.charHead.parse("abc") // Right('a')
```

## Composing Parsers

Use `flatMap` when the next transformation can fail:

```scala
summon[Parser[Int]].flatMap: n =>
  Either.cond(n >= 0, n, ParserError("negative value"))
```

Use `sequence` or `traverse` to collect multiple parsed values:

```scala
Parser.sequence(List(Right(1), Right(2))) // Right(List(1, 2))
Parser.traverse(List("1", "2"))(summon[Parser[Int]].parse)
// Right(List(1, 2))
```

## Lines And Blocks

`lines[A]` parses every physical line without trimming it. Empty lines are
significant.

```scala
Parser.lines[String].parse(" a \n\nb")
// Right(List(" a ", "", "b"))
```

Use `nonEmptyLines[A]` when empty lines should be skipped. Error paths retain
the original physical line numbers.

```scala
Parser.nonEmptyLines[Int].parse("1\n\nbad")
// Left(Error at Line[2]: 'bad' is not Int)
```

`blocks[A]` parses non-empty blocks separated by blank lines without trimming
the block contents.

```scala
Parser.blocks[String].parse("a\nb\n\nc")
// Right(List("a\nb", "c"))
```

## Splitting Tokens

`splitSeq[A]` splits a string by a regex and parses each token.

```scala
Parser.splitSeq[Int](",").parse("1, 2,, 3")
// Right(List(1, 2, 3))
```

Tokens are not trimmed. By default empty tokens are filtered
(`keepEmpty = false`). Set `keepEmpty = true` when empty tokens are meaningful;
trailing empty tokens are preserved.

```scala
Parser.splitSeq[String](",", keepEmpty = true).parse("a,,b,")
// Right(List("a", "", "b", ""))

Parser.splitSeq[String](",").parse("a, b")
// Right(List("a", " b"))
```

## Regex Matches

`matchedSeq[A]` extracts all regex matches and parses each matched string.

```scala
Parser.ints.parse("x=-3 y=10 z=0")
// Right(List(-3, 10, 0))
```

`Parser.ints` and `Parser.longs` are convenience parsers for noisy puzzle input.

## Building Records

`splitAs[T]` builds a case class, tuple, or named tuple from untrimmed split
tokens. Field parsers are derived from the target field types; numeric parsers
accept surrounding whitespace, while `Parser[String]` preserves it.

```scala
case class Point(x: Int, y: Int)

Parser.splitAs[Point](",").parse("3, 7")
// Right(Point(3, 7))
```

Empty fields are significant for `splitAs`; they are not filtered.

```scala
case class Item(name: String, count: Int)

Parser.splitAs[Item](",").parse(", 7")
// Right(Item("", 7))

Parser.splitAs[Item](",").parse("apple,")
// Left(Error at count: '' is not Int)
```

If repeated separators should behave like one separator, use a regex delimiter:

```scala
Parser.splitAs[(Int, Char, String)](" +").parse("-5  F  sst")
// Right((-5, F, sst))
```

`matchedAs[T]` builds the target type from regex capture groups. The regex must
match the whole input through `Regex.unapplySeq`. Use `.trimmed` when surrounding
whitespace should be ignored.

```scala
case class Rule(src: String, n: Int, dst: String)

val ruleParser = Parser.matchedAs[Rule]("""(\w+)\s*(-?\d+)->\s*(\w+)""".r)
ruleParser.parse("foo -42-> bar")
// Right(Rule("foo", -42, "bar"))
```

## Error Paths

Combinators prepend context to nested failures:

```scala
case class Vec3(x: Int, y: Int, z: Int)

Parser.lines(using Parser.splitAs[Vec3](",")).parse("""
  1, 2, 3
  4, oops, 6
""")
// Left(Error at Line[2].y: 'oops' is not Int)
```

Missing fields point at the missing field:

```scala
Parser.splitAs[Vec3](",").parse("1, 2")
// Left(Error at z: Missing field 'z')
```

Extra tokens are reported at the current level:

```scala
Parser.splitAs[Vec3](",").parse("1, 2, 3, 4")
// Left(Error: Extra tokens: [4])
```

## Choosing The Right Helper

- Use `Parser.ints` / `Parser.longs` for noisy numeric input.
- Use `Parser.lines(using p)` when every line is significant.
- Use `Parser.nonEmptyLines(using p)` when empty lines should be skipped.
- Use `Parser.blocks(using p)` for sectioned inputs.
- Use `Parser.splitSeq` for homogeneous token lists.
- Use `Parser.splitAs` for fixed-width records.
- Use `Parser.matchedAs` when field structure is best expressed by regex groups.
- Use `Parser.charHead` only when taking the leading character is intentional.
