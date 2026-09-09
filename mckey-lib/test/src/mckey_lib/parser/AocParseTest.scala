package mckey_lib.parser

import utest.*

object AocParseTest extends TestSuite:
  val tests = Tests {

    test("Cursor.takeWordHere and takeUntilWindow") {
      val c = Cursor("Game 42: rest")
      assert(c.expectLiteral("Game ").isRight)
      assert(c.takeUntilWindow(": ").map(_.rest).contains("42"))
      assert(c.takeRest() == "rest")

      val c2 = Cursor("red blue")
      assert(c2.takeWordHere().contains("red"))
      c2.skipHSpace()
      assert(c2.takeWordHere().contains("blue"))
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
      assert(summon[Parse[Int]].parse("42") == Right(42))
      assert(summon[Parse[Int]].parse("42\n") == Right(42))
      assert(summon[Parse[Int]].parseExact("42") == Right(42))
      assert(summon[Parse[Int]].parseExact("42\n").isLeft)
      assert(summon[Parse[Int]].parse(" 42").isLeft)
      assert(summon[Parse[Int]].parse("-7") == Right(-7))
      assert(summon[Parse[Int]].parse("+7") == Right(7))
      assert(summon[Parse[Int]].parse("+").isLeft)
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

    test("Parse.regex is anchored at the current position") {
      val hex = Parse.regex("[0-9a-fA-F]+".r, "hex")
      assert(hex.parse("dead") == Right("dead"))
      assert(hex.parse("DEAD") == Right("DEAD"))
      assert(hex.parseFrom(Cursor("zzdead")).isLeft)
      assert(Parse.extract[Rest]("[0-9a-fA-F]+".r).parse("zzdead").map(_.map(_.value)) == Right(List("dead")))
      assert(Parse.lit("0x").thenKeep(hex).parse("0xff") == Right("ff"))
      assert(hex.parse("dead!").isLeft)
      val as = Parse.regex("a*".r, "as")
      assert(as.parseFrom(Cursor("bbb")).isLeft)
      assert(as.opt.parseFrom(Cursor("bbb")) == Right(None))
      assert(as.parse("aaa") == Right("aaa"))
      val wire = Parse.regex("x\\d{2}".r, "wire")
      assert(wire.parse("x00") == Right("x00"))
      assert(wire.parse("y00").isLeft)
    }

    test("Word token; Boolean is a whole token") {
      assert(summon[Parse[Word]].parse("hello").map(_.value) == Right("hello"))
      assert(summon[Parse[Boolean]].parse("true") == Right(true))
      assert(summon[Parse[Boolean]].parse("false") == Right(false))
      assert(summon[Parse[Boolean]].parse("FALSE") == Right(false))
      assert(summon[Parse[Boolean]].parse("1").isLeft)
      assert(summon[Parse[Boolean]].parse("yes").isLeft)
      assert(summon[Parse[Boolean]].parse("ON").isLeft)
      assert(summon[Parse[Boolean]].parse("10").isLeft)
      assert(summon[Parse[Boolean]].parse("trueish").isLeft)
      assert(summon[Parse[Boolean]].parse("2").isLeft)
    }

    test("List[Int] lines (2019/01 style)") {
      val parsed = summon[Parse[List[Int]]].parse("12\n14\n1969")
      assert(parsed == Right(List(12, 14, 1969)))
      assert(Parse.chooseSeparator("12\n14") == "line")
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
      assert(Parse.chooseSeparator("10 20 30") == "hws")
    }

    test("trailing newline does not promote CSV or whitespace to lines") {
      assert(Parse.chooseSeparator("1,2,3\n") == ",")
      assert(summon[Parse[List[Int]]].parse("1,2,3\n") == Right(List(1, 2, 3)))
      assert(summon[Parse[Array[Int]]].parse("1,9,10,3\n").map(_.toList) == Right(List(1, 9, 10, 3)))
      assert(Parse.chooseSeparator("10 20 30\n") == "hws")
      assert(summon[Parse[List[Int]]].parse("10 20 30\n") == Right(List(10, 20, 30)))
      assert(summon[Parse[List[Int]]].parse("1\n2\n3\n") == Right(List(1, 2, 3)))
      assert(Parse.chooseSeparator("1\n2\n3\n\n") == "line")
      assert(summon[Parse[List[Int]]].parse("1\n2\n3\n\n") == Right(List(1, 2, 3)))
      assert(Parse.chooseSeparator("1\n\n") == "glued")
      assert(summon[Parse[List[Int]]].parse("1\n\n") == Right(List(1)))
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
      assert(summon[Parse[Int]].sepBy(Sep.Exact(",")).parse("10,20,30") == Right(List(10, 20, 30)))
      assert(summon[Parse[Int]].sepBy(Sep.Hws).parse("1  2  3") == Right(List(1, 2, 3)))
      assert(summon[Parse[Int]].sepBy(Sep.line).parse("1\n2") == Right(List(1, 2)))
      assert(summon[Parse[Int]].sepBy(Sep.blocks).parse("1\n\n2") == Right(List(1, 2)))
      assert(summon[Parse[Int]].sepBy1(Sep.Exact(",")).parse("1,2") == Right(List(1, 2)))
    }

    test("short names words / csv / glued / int") {
      assert(Parse.int.parse("42") == Right(42))
      assert(Parse.long.parse("9") == Right(9L))
      assert(Parse.int.words.parse("1  2  3") == Right(List(1, 2, 3)))
      assert(Parse.words(Parse.int).parse("1  2") == Right(List(1, 2)))
      assert(Parse.int.csv.parse("1, 2, 3") == Right(List(1, 2, 3)))
      assert(Parse.csv(Parse.int).parse("1,2") == Right(List(1, 2)))
      assert(Parse.int.words.lines.parse("1 2\n3 4") == Right(List(List(1, 2), List(3, 4))))
      assert(Parse.lines(Parse.words(Parse.int)).parse("1 2\n3 4") == Right(List(List(1, 2), List(3, 4))))
      import mckey_lib.geometry.grid.Dir
      assert(Parse.glued(summon[Parse[Dir]]).parse("^>v<") == Right(List(Dir.N, Dir.E, Dir.S, Dir.W)))
      assert(summon[Parse[Dir]].glued.parse("^>v<") == Right(List(Dir.N, Dir.E, Dir.S, Dir.W)))
    }

    test("parseExact is leftover-on-normalized-window, not original bytes") {
      assert(summon[Parse[Int]].parseExact("42") == Right(42))
      assert(summon[Parse[Int]].parseExact("42\n").isLeft)
      assert(summon[Parse[List[Int]]].parseExact("42\n") == Right(List(42)))
    }

    test("malformed collection is committed; attempt restores empty failure") {
      val list = summon[Parse[Int]].sepBy(",")
      val c = Cursor("1,x")
      assert(list.parseFrom(c).isLeft)
      assert(c.absolutePos == 0)
      assert(list.opt.parseFrom(Cursor("1,x")).isLeft)
      assert((list | Parse.pure(List(0))).parse("1,x").isLeft)
      assert(list.attempt.opt.parseFrom(Cursor("1,x")) == Right(None))
      assert((list.attempt | Parse.pure(List(0))).parseFrom(Cursor("1,x")) == Right(List(0)))
      val overflow = "1,2147483648"
      assert(list.opt.parse(overflow).isLeft)
      assert(list.attempt.opt.parseFrom(Cursor(overflow)) == Right(None))
    }

    test("cut makes even empty failure committed") {
      val p = Parse.lit("foo").cut | Parse.lit("bar")
      assert(p.parse("bar").isLeft)
      assert((Parse.lit("foo") | Parse.lit("bar")).parse("bar").isRight)
    }

    test("sepBy keeps empty comma fields and drops empty space fields") {
      assert(summon[Parse[Int]].sepBy(",").parse("1,,2").isLeft)
      assert(summon[Parse[Int]].sepBy(",", dropEmpty = true).parse("1,,2") == Right(List(1, 2)))
      assert(summon[Parse[Int]].sepBy("hws").parse("41  48  83") == Right(List(41, 48, 83)))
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
      assert(summon[Parse[Int]].sepBy("hws").parse("1 2 3") == Right(List(1, 2, 3)))
      // zero-width success must stop; leftover input is rejected by parse()
      assert(Parse.opt(summon[Parse[Int]]).many.parseFrom(Cursor("x")) == Right(Nil))
      assert(Parse.opt(summon[Parse[Int]]).many.parse("x").isLeft)
    }

    test("flatMap / zip / thenKeep / keepThen / between") {
      val int = summon[Parse[Int]]
      val pair = int.keepThen(Parse.lit(",")).zip(int)
      assert(pair.parse("3,4") == Right((3, 4)))
      assert(Parse.zip(int, Parse.lit("x").thenKeep(int)).parse("3x4") == Right((3, 4)))
      assert(int.keepThen(Parse.lit("x")).parse("7x") == Right(7))
      assert(Parse.lit("x").thenKeep(int).parse("x9") == Right(9))
      assert(int.between(Parse.lit("("), Parse.lit(")")).parse("(8)") == Right(8))
      assert(int.between(Parse.lit("("), Parse.lit(")")).parse("8").isLeft)
      val viaFor =
        for
          x <- int
          _ <- Parse.lit("-")
          y <- int
        yield (x, y)
      assert(viaFor.parse("10-25") == Right((10, 25)))
      val twice = int.flatMap(n => Parse.lit(",").thenKeep(int).map(n -> _))
      assert(twice.parse("2,9") == Right((2, 9)))
      assert(pair.opt.parseFrom(Cursor("3,x")).isLeft)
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
      val err = ParseError("bad").inField("cnt").inField("cube")
      assert(err.path == "cube.cnt")
      assert(err.toString.contains("cube.cnt"))
    }

    test("ParseError line/col/snippet are derived from offset") {
      val err = ParseError.at("a\nbX", 3, "boom")
      assert(err.line == 2)
      assert(err.col == 2)
      assert(err.snippet == "bX")
      assert(err.toString.contains("2:2"))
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

    test("A1: leftover space is not skipped by leaves") {
      assert(summon[Parse[Int]].opt.parse("").isRight)
      assert(summon[Parse[Int]].opt.parse("42") == Right(Some(42)))
      assert(summon[Parse[Int]].parse(" 42").isLeft)
      assert((summon[Parse[Int]] | summon[Parse[Word]].map(_ => 0)).parse("foo") == Right(0))
      assert(summon[Parse[List[Int]]].parse("1 2 3") == Right(List(1, 2, 3)))
    }

    test("sepBy is strict and does not consult the ladder") {
      assert(summon[Parse[Int]].sepBy(";").parse("1\n2").isLeft)
      assert(summon[Parse[Int]].sepBy(";").parse("1;2") == Right(List(1, 2)))
    }

    test("Double stops at the next delimiter like Int") {
      assert(summon[Parse[Double]].sepBy(",").parse("3.14,2") == Right(List(3.14, 2.0)))
      assert(summon[Parse[Double]].parse("-2.5e1") == Right(-25.0))
      val incomplete = Cursor("1e+")
      assert(summon[Parse[Double]].parseFrom(incomplete) == Right(1.0))
      assert(incomplete.rest == "e+")
    }

    test("splitRanges rejects a multi-char sep that crosses the window") {
      val ranges = Sep.splitRanges("ab->cd", 0, 3, Sep.Exact("->"))
      assert(ranges == List((0, 3)))
    }

    test("Blank extra LFs are one separator, not interior empty blocks") {
      val text = "a\n\n\n\nb"
      val blank = Sep.splitRanges(text, 0, text.length, Sep.Blank(false))
      assert(blank == List((0, 1), (5, 6)))
      val exact = Sep.splitRanges(text, 0, text.length, Sep.Exact("\n\n"))
      assert(exact == List((0, 1), (3, 3), (5, 6)))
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
      assert(Sep.parseSpec("hws") == Right(Sep.Hws))
      assert(Sep.parseSpec("line") == Right(Sep.Newline(true)))
      assert(Sep.parseSpec("blocks") == Right(Sep.Blank(true)))
      assert(Sep.parseSpec("glued") == Right(Sep.Glued))
      assert(Sep.parseSpec("comma") == Right(Sep.comma))
      assert(Sep.parseSpec(",") == Right(Sep.Exact(",")))
      assert(summon[Parse[Int]].sepBy("comma").parse("1, 2, 3") == Right(List(1, 2, 3)))
      assert(summon[Parse[Int]].sepBy(Sep.comma).parse("1,\t2") == Right(List(1, 2)))
      assert(summon[Parse[Int]].sepBy(",").parse("1, 2, 3").isLeft)
      assert(Sep.parseSpec(" ").map(_.key) == Right(" "))
      assert(Sep.parseSpec("\n").map(_.key) == Right("\n"))
      assert(Sep.parseSpec("nl").isLeft)
      assert(Sep.parseSpec("ws").isLeft)
      assert(Sep.parseSpec("").isLeft)
      assert(summon[Parse[Int]].sepBy("hws").parse("1  2") == Right(List(1, 2)))
      assert(summon[Parse[Int]].sepBy("nl").parse("1\n2").isLeft)
      assert(summon[Parse[Int]].sepBy("").parse("1,2").isLeft)
    }

    test("glued repeats an element across newlines") {
      import mckey_lib.geometry.grid.Dir
      assert(Parse.glued(summon[Parse[Dir]]).parse("^>v<\n^") == Right(List(Dir.N, Dir.E, Dir.S, Dir.W, Dir.N)))
      assert(summon[Parse[List[Dir]]].parse("^>v<") == Right(List(Dir.N, Dir.E, Dir.S, Dir.W)))
      assert(summon[Parse[List[Dir]]].parse("^>v<x").isLeft)
      assert(summon[Parse[Dir]].opt.parseFrom(Cursor("X")) == Right(None))
      assert(Parse.glued(summon[Parse[Int]]).parse("\n\n\n") == Right(Nil))
    }

    test("Boolean unknown word is a committed failure") {
      assert(summon[Parse[Boolean]].opt.parseFrom(Cursor("truth")).isLeft)
      assert((summon[Parse[Boolean]] | Parse.pure(false)).parse("truth").isLeft)
      assert(summon[Parse[Boolean]].opt.parse("") == Right(None))
    }

    test("Int overflow is a committed failure") {
      val overflow = "2147483648"
      assert(summon[Parse[Int]].parse(overflow).isLeft)
      assert(summon[Parse[Int]].opt.parseFrom(Cursor(overflow)).isLeft)
      assert((summon[Parse[Int]] | summon[Parse[Word]].map(_ => 0)).parse(overflow).isLeft)
      val longOverflow = "9223372036854775808"
      assert(summon[Parse[Long]].opt.parseFrom(Cursor(longOverflow)).isLeft)
    }

    test("ParseError path joins an index without a dot") {
      val err = ParseError("bad").inField("cnt").inField("[2]").inField("rounds")
      assert(err.path == "rounds[2].cnt")
    }

    test("Cursor.restore cannot move left of the window base") {
      val sub = Cursor("abcdef").absoluteWindow(2, 6)
      var threw = false
      try sub.restore(0)
      catch case _: IllegalArgumentException => threw = true
      assert(threw)
      sub.restore(2)
      assert(sub.absolutePos == 2)
    }

    test("empty quoted separator is rejected") {
      assert(Sep.parseSpec("''").isLeft)
      assert(Sep.parseSpec("\"\"").isLeft)
      assert(summon[Parse[Int]].sepBy("''").parse("123").isLeft)
    }

    test("empty takeUntil stop is rejected") {
      assert(Cursor("abc").takeUntilWindow("").isLeft)
      assert(Parse.valueUntil[Int]("").parse("42").isLeft)
    }

    test("Line on an empty window is an empty line") {
      assert(summon[Parse[Line]].parse("").map(_.value) == Right(""))
      assert(summon[Parse[Line]].parse("\n").map(_.value) == Right(""))
      assert(
        summon[Parse[Line]].sepBy("\n").parse("a\n\nb").map(_.map(_.value)) ==
          Right(List("a", "", "b"))
      )
    }

    test("Parse[Set] drops duplicates") {
      assert(summon[Parse[Set[Int]]].parse("1,2,1") == Right(Set(1, 2)))
    }

    test("quoted separator escapes") {
      assert(Sep.parseSpec("'\\n'") == Right(Sep.Exact("\n")))
      assert(Sep.parseSpec("'\\t'") == Right(Sep.Exact("\t")))
      assert(Sep.parseSpec("'\\\\'") == Right(Sep.Exact("\\")))
      assert(Sep.parseSpec("'\n'") == Right(Sep.Exact("\n")))
      assert(Sep.parseSpec("\",\"") == Right(Sep.Exact(",")))
      assert(Sep.parseSpec("'\\x'").isLeft)
    }

    test("sepBy1 / lines1 / blocks1 on empty input are empty failures") {
      val one = summon[Parse[Int]].sepBy1(",") | Parse.pure(List(0))
      assert(one.parse("") == Right(List(0)))
      val lines = Parse.lines1[Int] | Parse.pure(List(-1))
      assert(lines.parse("") == Right(List(-1)))
      val blocks = Parse.blocks1[Int] | Parse.pure(List(-2))
      assert(blocks.parse("") == Right(List(-2)))
      assert(summon[Parse[Int]].sepBy1(",").parse("1,2") == Right(List(1, 2)))
    }

    test("Char always consumes one character") {
      assert(summon[Parse[Char]].opt.parse("") == Right(None))
      assert(summon[Parse[Char]].opt.parse("x") == Right(Some('x')))
      val onlyA = Parse.from[Char]: c =>
        summon[Parse[Char]].parseFrom(c).flatMap: ch =>
          if ch == 'a' then Right(ch) else Left(c.error(s"expected 'a', got '$ch'"))
      assert(onlyA.opt.parseFrom(Cursor("b")).isLeft)
      assert(onlyA.opt.parse("") == Right(None))
    }

    test("parseExact rejects a trailing newline that parse allows") {
      assert(summon[Parse[Int]].parse("7\n") == Right(7))
      assert(summon[Parse[Int]].parseExact("7\n").isLeft)
    }

    test("detached ParseError has no fake 1:1 position") {
      assert(ParseError("bad value").toString == "parse error: bad value")
      assert(ParseError("bad value").inField("n").toString == "parse error (n): bad value")
      val empty = Cursor("").error("expected Int")
      assert(empty.toString.contains("1:1"))
      assert(empty.toString.contains("expected Int"))
    }

    test("validate attaches a semantic error to the token start") {
      val turn = Parse.regex("[LR]\\d+".r, "turn").validate: s =>
        s.tail.toIntOption
          .map(n => if s.head == 'L' then -n else n)
          .toRight("invalid turn")
      assert(turn.parse("L12") == Right(-12))
      assert(turn.parse("R4") == Right(4))
      val positive = summon[Parse[Int]].validate(n => if n > 0 then Right(n) else Left("must be positive"))
      val err = positive.parse("-4").swap.toOption.get
      assert(err.message == "must be positive")
      assert(err.col == 1)
      assert(err.source.isDefined)
    }

    test("Cursor.preview escapes control characters") {
      assert(Cursor.preview("a\nb") == "\"a\\nb\"")
      assert(Cursor.preview("a\t\"\\") == "\"a\\t\\\"\\\\\"")
      assert(Cursor.preview("\u0001").contains("\\u0001"))
    }

    test("Cursor.charAt stays inside the window") {
      val sub = Cursor("abcdef").absoluteWindow(2, 6)
      assert(sub.charAt(0) == 'c')
      assert(sub.charAt(sub.remaining - 1) == 'f')
      var threw = false
      try sub.charAt(sub.remaining)
      catch case _: IllegalArgumentException => threw = true
      assert(threw)
      var threwNeg = false
      try sub.charAt(-1)
      catch case _: IllegalArgumentException => threwNeg = true
      assert(threwNeg)
    }

    test("fitSnippet uses a full window near the end of a long line") {
      val line = "a" * 1000
      val err = ParseError.at(line, 999, "boom")
      val shown = err.toString.split('\n')(1)
      val body = shown.replace("…", "")
      assert(body.length >= 70)
      val (_, caret) = ParseError.fitSnippet("abc", 0)
      assert(caret == 1)
    }

    test("empty typed separator is rejected") {
      val err = summon[Parse[Int]].sepBy(Sep.Exact("")).parse("123").swap.toOption.get
      assert(err.message.contains("empty separator"))
      assert(summon[Parse[Int]].sepBy(Sep.Exact(",", dropEmpty = true)).parse("1,,2") == Right(List(1, 2)))
    }

    test("quoted \\\\r separator is rejected") {
      assert(Sep.parseSpec("'\\r'").isLeft)
    }

    test("Layer 1 comma trims outer horizontal padding") {
      assert(summon[Parse[List[Int]]].parse("  1,2,3  ") == Right(List(1, 2, 3)))
    }

    test("regex empty-match error names the pattern") {
      val as = Parse.regex("a*".r, "as")
      val err = as.parseFrom(Cursor("bbb")).swap.toOption.get
      assert(err.message.contains("empty string"))
    }

    test("either drops a conflicting path when merging") {
      val left = Parse.field("a", Parse.lit("foo"))
      val right = Parse.field("b", Parse.lit("bar"))
      val err = (left | right).parse("x").swap.toOption.get
      assert(err.path.isEmpty)
      assert(err.message.contains("one of"))
    }

    test("either flattens nested expected one of") {
      val a = Parse.from[Int](c => Left(c.error("expected A")))
      val b = Parse.from[Int](c => Left(c.error("expected B")))
      val c = Parse.from[Int](c => Left(c.error("expected C")))
      val err = (a | b | c).parse("x").swap.toOption.get
      assert(err.message == "expected one of: A | B | C")
      assert(!err.message.contains("one of: one of:"))
    }

    test("either does not merge a semantic error into expected one of") {
      val expected = Parse.from[Int](c => Left(c.error("expected identifier")))
      val semantic = Parse.from[Int](c => Left(c.error("invalid Int: 999999999999")))
      val err = (expected | semantic).parse("x").swap.toOption.get
      assert(err.message == "invalid Int: 999999999999")
      assert(!err.message.contains("one of"))
    }

    test("emap positions a detached error at the token start") {
      val parser =
        Parse.regex("\\d+".r, "number").emap: _ =>
          Left(ParseError("semantic failure"))
      val c = Cursor("xx42yy")
      c.advance(2)
      val err = parser.parseFrom(c).swap.toOption.get
      assert(err.source.contains(c.origin))
      assert(err.offset == 2)
      assert(err.col == 3)
      assert(c.absolutePos == 4)
      val kept = Parse.regex("\\d+".r, "number").emap: _ =>
        Left(ParseError.at("explicitly-positioned", 9, "explicit"))
      val explicit = kept.parse("42").swap.toOption.get
      assert(explicit.source.contains("explicitly-positioned"))
      assert(explicit.offset == 9)
    }

    test("Cursor.peek does not overflow; advance is strict") {
      val c = Cursor("abc")
      c.advance(1)
      assert(c.peek(Int.MaxValue) == "bc")
      assert(c.peek(-3) == "")
      var threw = false
      try c.advance(c.remaining + 1)
      catch case _: IllegalArgumentException => threw = true
      assert(threw)
      c.advance(c.remaining)
      assert(c.isEmpty)
    }

    test("Cursor constructor rejects an invalid window") {
      var threw = false
      try new Cursor("ab", 5, 1)
      catch case _: IllegalArgumentException => threw = true
      assert(threw)
    }

    test("extract rejects a zero-width match") {
      val err = Parse.extract[Int]("""\d*""".r).parse("a1").swap.toOption.get
      assert(err.message.contains("empty string"))
      assert(err.col == 1)
      val c = Cursor("a1")
      assert(Parse.extract[Int]("""\d*""".r).parseFrom(c).isLeft)
      assert(c.absolutePos == 0)
    }

    test("valueUntil consumes the stop literal even on fragment failure") {
      val c = Cursor("xx|rest")
      assert(Parse.valueUntil[Int]("|").parseFrom(c).isLeft)
      assert(c.absolutePos == 3)
      assert(c.rest == "rest")
    }
  }
