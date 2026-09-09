# ReadParse (`Parser[A]`)

Legacy fragment parser in package `mckey_lib.parser.readparse` (this directory,
`mckey_lib/readparse/`): combinators, case-class derivation (`splitAs` /
`matchedAs`), and path-bearing `ParserError`.

Day solutions use [[mckey_lib.parser.Parse]] instead. Keep this module for
worksheets and tests that still need `splitAs` / `matchedAs`.

## Imports

```scala
import mckey_lib.parser.readparse.{Parser, ParserError}
import Parser.{*, given}
```

Internally the result is `ReadParsed[A] = Either[ParserError, A]`.
The name `Parsed[A]` belongs to [[mckey_lib.parser.Parse]] (`Either[ParseError, A]`).

## Primitive parsers

```scala
summon[Parser[Int]].parse(" 42 ")       // Right(42)
summon[Parser[Long]].parse("-1000")     // Right(-1000L)
summon[Parser[String]].parse(" x ")     // Right(" x ")
summon[Parser[Char]].parse("x")         // Right('x')
Parser.charHead.parse("abc")            // Right('a')
```

## Lines, blocks, split

```scala
Parser.lines[Int].parse("1\n2")
Parser.nonEmptyLines[Int].parse("1\n\n2")
Parser.blocks[String].parse("a\nb\n\nc")
Parser.splitSeq[Int](",").parse("1, 2,, 3")
Parser.splitAs[Point](",").parse("3, 7")
Parser.matchedAs[Rule]("""(\w+)\s*(-?\d+)->\s*(\w+)""".r)
Parser.ints.parse("x=-3 y=10 z=0")
```

Empty lines are significant for `lines`. `splitAs` does not drop empty fields.
Use a regex delimiter such as `" +"` when repeated separators are one separator.

## Choosing a helper

- `Parser.ints` / `Parser.longs` — noisy numeric text
- `Parser.lines` — every physical line matters
- `Parser.nonEmptyLines` — skip empty lines
- `Parser.blocks` — blank-line sections
- `Parser.splitSeq` — homogeneous tokens
- `Parser.splitAs` — fixed-width records
- `Parser.matchedAs` — regex capture groups
