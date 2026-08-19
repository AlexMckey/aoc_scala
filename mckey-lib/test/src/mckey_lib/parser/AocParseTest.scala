package mckey_lib.parser

import utest.*

object AocParseTest extends TestSuite:
  val tests = Tests {

    test("Cursor.takeWord and takeUntilLiteral") {
      val c = Cursor("Game 42: rest")
      assert(c.expectLiteral("Game ").isRight)
      assert(c.takeUntilLiteral(": ").contains("42"))
      assert(c.takeRest() == "rest")

      val c2 = Cursor("red blue")
      assert(c2.takeWord().contains("red"))
      assert(c2.takeWord().contains("blue"))
    }

    test("Cursor line/col for errors") {
      val c = Cursor("a\nbX")
      c.expectLiteral("a\nb").foreach(_ => ())
      val err = c.error("boom")
      assert(err.line == 2)
      assert(err.col == 2)
    }

    test("Cursor normalizes CRLF in one place") {
      val c = Cursor("a\r\n\r\nb")
      assert(c.origin == "a\n\nb")
    }

    test("Parse[Int]/Parse[Long] with sign and trailing junk rejection") {
      assert(summon[Parse[Int]].parse(" 42 ") == Right(42))
      assert(summon[Parse[Int]].parse("-7") == Right(-7))
      assert(summon[Parse[Int]].parse("x").isLeft)
      assert(summon[Parse[Long]].parse("1234567890123") == Right(1234567890123L))
    }

    test("Word / Rest / Line / Digits / Bits") {
      assert(summon[Parse[Word]].parse("COM").map(_.value) == Right("COM"))
      assert(summon[Parse[Rest]].parse(" anything here ").map(_.value) == Right(" anything here "))
      assert(summon[Parse[Line]].parse(" 45 64  387 23").map(_.value) == Right(" 45 64  387 23"))
      assert(summon[Parse[List[Line]]].parse("a b\nc d").map(_.map(_.value)) == Right(List("a b", "c d")))
      assert(summon[Parse[Digits]].parse("987654").map(_.toList) == Right(List(9, 8, 7, 6, 5, 4)))
      assert(summon[Parse[Bits]].parse(".##.").map(_.toList) == Right(List(false, true, true, false)))
    }

    test("Parse.extract pulls every regex match") {
      val muls = Parse.extract[Rest]("""mul\(\d+,\d+\)""".r).parse("xmul(2,4)%mul(3,7)!")
      assert(muls.map(_.map(_.value)) == Right(List("mul(2,4)", "mul(3,7)")))
      assert(Parse.extract[Int]("""-?\d+""".r).parse("x=-3 y=10") == Right(List(-3, 10)))
    }

    test("Word token; Boolean is a whole token") {
      assert(summon[Parse[Word]].parse("hello").map(_.value) == Right("hello"))
      assert(summon[Parse[Boolean]].parse("1") == Right(true))
      assert(summon[Parse[Boolean]].parse("false") == Right(false))
      assert(summon[Parse[Boolean]].parse("FALSE") == Right(false))
      assert(summon[Parse[Boolean]].parse("10").isLeft)
      assert(summon[Parse[Boolean]].parse("trueish").isLeft)
    }

    test("List[Int] lines (2019/01 style)") {
      val parsed = summon[Parse[List[Int]]].parse("12\n14\n1969")
      assert(parsed == Right(List(12, 14, 1969)))
      assert(Parse.chooseSeparator("12\n14") == "\n")
    }

    test("Array[Int] / List[Int] commas (2019/02 style)") {
      val list = summon[Parse[List[Int]]].parse("1,9,10,3,2,3,11,0")
      assert(list == Right(List(1, 9, 10, 3, 2, 3, 11, 0)))
      val arr = summon[Parse[Array[Int]]].parse("1,2,3")
      assert(arr.map(_.toList) == Right(List(1, 2, 3)))
      assert(Parse.chooseSeparator("1,2,3") == ",")
    }

    test("CSV with spaces still chooses comma") {
      assert(Parse.chooseSeparator("1, 2, 3") == ",")
      assert(summon[Parse[List[Int]]].parse("1, 2, 3") == Right(List(1, 2, 3)))
    }

    test("whitespace list when no comma/newline") {
      assert(summon[Parse[List[Int]]].parse("10 20 30") == Right(List(10, 20, 30)))
      assert(Parse.chooseSeparator("10 20 30") == " ")
    }

    test("trailing newline does not promote CSV or whitespace to lines") {
      assert(Parse.chooseSeparator("1,2,3\n") == ",")
      assert(summon[Parse[List[Int]]].parse("1,2,3\n") == Right(List(1, 2, 3)))
      assert(summon[Parse[Array[Int]]].parse("1,9,10,3\n").map(_.toList) == Right(List(1, 9, 10, 3)))
      assert(Parse.chooseSeparator("10 20 30\n") == " ")
      assert(summon[Parse[List[Int]]].parse("10 20 30\n") == Right(List(10, 20, 30)))
      assert(summon[Parse[List[Int]]].parse("1\n2\n3\n") == Right(List(1, 2, 3)))
      assert(Parse.chooseSeparator("1\n2\n3\n\n") == "\n")
      assert(summon[Parse[List[Int]]].parse("1\n2\n3\n\n") == Right(List(1, 2, 3)))
    }

    test("List[(Int,Int)] lines × spaces (2024/01 style)") {
      val parsed = summon[Parse[List[(Int, Int)]]].parse("3   4\n1  2\n")
      assert(parsed == Right(List((3, 4), (1, 2))))
    }

    test("List[List[Int]] lines × spaces") {
      val parsed = summon[Parse[List[List[Int]]]].parse("1 2 3\n4 5 6")
      assert(parsed == Right(List(List(1, 2, 3), List(4, 5, 6))))
    }

    test("List[Digits] banks (2025/03a style)") {
      val parsed = summon[Parse[List[Digits]]].parse("987\n654")
      assert(parsed.map(_.map(_.toList)) == Right(List(List(9, 8, 7), List(6, 5, 4))))
    }

    test("Parse[List[Line]] keeps leading and trailing spaces") {
      val parsed = summon[Parse[List[Line]]].parse("12 3\n 4 5\n+  *  ")
      assert(parsed.map(_.map(_.value)) == Right(List("12 3", " 4 5", "+  *  ")))
    }

    test("blocks combinator for List[List[Int]]") {
      val blocks = Parse.blocks(using summon[Parse[List[Int]]]).parse("1\n2\n\n3\n4")
      assert(blocks == Right(List(List(1, 2), List(3, 4))))
    }

    test("sepBy explicit") {
      val p = summon[Parse[Int]].sepBy(",")
      assert(p.parse("10,20,30") == Right(List(10, 20, 30)))
    }

    test("sepBy keeps empty comma fields and drops empty space fields") {
      assert(summon[Parse[Int]].sepBy(",").parse("1,,2").isLeft)
      assert(summon[Parse[Int]].sepBy(",", dropEmpty = true).parse("1,,2") == Right(List(1, 2)))
      assert(summon[Parse[Int]].sepBy(" ").parse("41  48  83") == Right(List(41, 48, 83)))
    }

    test("lines / blocks combinators") {
      assert(Parse.lines[Int].parse("1\n2\n\n3") == Right(List(1, 2, 3)))
      val blocks = Parse.blocks(using summon[Parse[Rest]]).parse("a\nb\n\nc")
      assert(blocks.map(_.map(_.value)) == Right(List("a\nb", "c")))
    }

    test("two comma-lists split by a newline") {
      @fmt("{a:,}\n{b:,}")
      case class PairWires(a: List[Int], b: List[Int]) derives Parse
      assert(summon[Parse[PairWires]].parse("1,2,3\n4,5") == Right(PairWires(List(1, 2, 3), List(4, 5))))
    }

    test("valueUntil + lit for pipe pair") {
      val c = Cursor("47|53")
      val a = Parse.valueUntil[Int]("|").parseFrom(c)
      val b = summon[Parse[Int]].parseFrom(c)
      assert(a == Right(47))
      assert(b == Right(53))
    }

    test("many / opt") {
      val c = Cursor("12")
      assert(summon[Parse[Int]].parseFrom(c) == Right(12))

      assert(Parse.opt(summon[Parse[Int]]).parse("") == Right(None))
      assert(Parse.opt(summon[Parse[Int]]).parse("9") == Right(Some(9)))
      assert(summon[Parse[Int]].many.parse("1 2 3") == Right(List(1, 2, 3)))
      // zero-width success must stop; leftover input is rejected by parse()
      assert(Parse.opt(summon[Parse[Int]]).many.parseFrom(Cursor("x")) == Right(Nil))
      assert(Parse.opt(summon[Parse[Int]]).many.parse("x").isLeft)
    }

    test("either without consume") {
      val p = Parse.lit("foo") | Parse.lit("bar")
      assert(p.parse("bar").isRight)
      assert(p.parse("foo").isRight)
      assert(p.parse("baz").isLeft)
    }

    test("sepBy error path uses the element index") {
      val err = summon[Parse[Int]].sepBy(",").parse("1,2,x").swap.toOption.get
      assert(err.path.contains("[2]"))
      assert(err.col == 5)
    }

    test("ParseError path accumulation") {
      val err = ParseError.at(2, 3, "bad").inField("cnt").inField("cube")
      assert(err.path == "cube.cnt")
      assert(err.toString.contains("2:3"))
      assert(err.toString.contains("cube.cnt"))
    }

    test("parse error shows caret on the source line") {
      val err = summon[Parse[Int]].parse("x").swap.toOption.get
      assert(err.toString.contains("expected Int"))
      assert(err.toString.contains("x"))
      assert(err.toString.contains("^"))
    }

    test("chunked list error keeps absolute column") {
      val err = summon[Parse[List[Int]]].parse("1,2,x").swap.toOption.get
      assert(err.line == 1)
      assert(err.col == 5)
      assert(err.toString.contains("^"))
    }

    test("A1: whitespace skip is not commit") {
      assert(summon[Parse[Int]].opt.parse(" ") == Right(None))
      assert(summon[Parse[Int]].opt.parse("  42") == Right(Some(42)))
      assert(summon[Parse[Int]].opt.parse("  x").isLeft)
      assert((summon[Parse[Int]] | summon[Parse[Word]].map(_ => 0)).parse("  foo") == Right(0))
      assert(summon[Parse[Int]].many.parse("1 2 3") == Right(List(1, 2, 3)))
    }

    test("sepBy is strict and does not consult the ladder") {
      assert(summon[Parse[Int]].sepBy(";").parse("1\n2").isLeft)
      assert(summon[Parse[Int]].sepBy(";").parse("1;2") == Right(List(1, 2)))
    }

    test("Double stops at the next delimiter like Int") {
      assert(summon[Parse[Double]].sepBy(",").parse("3.14,2") == Right(List(3.14, 2.0)))
      assert(summon[Parse[Double]].parse(" -2.5e1 ") == Right(-25.0))
    }

    test("splitRanges rejects a multi-char sep that crosses the window") {
      val ranges = Sep.splitRanges("ab->cd", 0, 3, Sep.Exact("->"))
      assert(ranges == List((0, 3)))
    }

    test("Layer 1 wrong nesting names the selected separator") {
      val err = summon[Parse[List[Int]]].parse("1 2\n3 4").swap.toOption.get
      assert(err.message.contains("separator"))
      assert(err.message.contains("Layer 1"))
    }

    test("explainSeparator reports the ladder choice") {
      val text = Parse.explainSeparator("1,2,3\n")
      assert(text.contains("\",\""))
    }

    test("Cursor.preview always quotes") {
      assert(Cursor.preview("short") == "\"short\"")
      assert(Cursor.preview("abcdefghijklmnopqr").startsWith("\"abcdefghijklmnop"))
      assert(Cursor.preview("abcdefghijklmnopqr").endsWith("…\""))
    }

    test("either merges expected tokens at the same offset") {
      val err = (Parse.lit("foo") | Parse.lit("bar")).parse("baz").swap.toOption.get
      assert(err.message.contains("one of") || err.message.contains("foo"))
    }

    test("named Sep specs") {
      assert(Sep.parseSpec("ws") == Right(Sep.Ws))
      assert(Sep.parseSpec(" ") == Right(Sep.Ws))
      assert(Sep.parseSpec("nl") == Right(Sep.Newline(false)))
      assert(Sep.parseSpec("\n") == Right(Sep.Newline(false)))
      assert(Sep.parseSpec("lines") == Right(Sep.Newline(true)))
      assert(Sep.parseSpec("blank") == Right(Sep.Blank(false)))
      assert(Sep.parseSpec("glued") == Right(Sep.Glued))
      assert(Sep.parseSpec("").isLeft)
      assert(summon[Parse[Int]].sepBy("ws").parse("1  2\n3") == Right(List(1, 2, 3)))
    }

    test("glued repeats an element across whitespace") {
      import mckey_lib.geometry.grid.Dir
      assert(Parse.glued(summon[Parse[Dir]]).parse("^>v<\n^") == Right(List(Dir.N, Dir.E, Dir.S, Dir.W, Dir.N)))
    }
  }
