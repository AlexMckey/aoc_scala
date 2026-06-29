package mckey_lib.parser

import mckey_lib.aoc_sol.AOCError
import utest.*

object ParserTest extends TestSuite:
  private case class Point(x: Int, y: Int)
  private case class BlockInput(numbers: List[Int], label: String)
  private case class MaybeName(name: String, count: Int)
  private case class Player(name: String, score: Long, active: Boolean)

  private val NumberRegex = "-?\\d+".r
  private val PlayerRegex = "player=(\\w+); score=(-?\\d+); active=(true|false|1|0)".r

  val tests = Tests {
    test("Parser.lines preserves whitespace and empty lines") {
      val parsed = Parser.lines[String].parse(" a \r\n\r\nb  ")

      assert(parsed == Right(List(" a ", "", "b  ")))
    }

    // ======================================================================
    // ParserError / Parsed extensions
    // ======================================================================
    test("ParserError.toString — показывает сообщение без path") {
      val error = ParserError("bad input")

      assert(error.toString == "Error: bad input")
    }

    test("ParserError.prepend — накапливает путь к ошибке") {
      val error = ParserError("bad input").prepend("field").prepend("root")

      assert(error.path == "root.field")
      assert(error.toString == "Error at root.field: bad input")
    }

    test("Parsed.toEResult — преобразует ParserError в AOCError.ParseError") {
      val parsed: Parsed[Int] = Left(ParserError("bad input", "Lines[0]"))

      val result = parsed.toEResult

      assert(result == Left(AOCError.ParseError("Error at Lines[0]: bad input")))
    }

    // ======================================================================
    // Базовые primitive parsers
    // ======================================================================
    test("Parser[Int] — парсит Int с пробелами") {
      assert(summon[Parser[Int]].parse(" 42 ") == Right(42))
      assert(summon[Parser[Int]].parse("x").left.exists(_.msg == "'x' is not Int"))
    }

    test("Parser[Long] — парсит Long и возвращает ошибку для мусора") {
      assert(summon[Parser[Long]].parse(" 1234567890123 ") == Right(1234567890123L))
      assert(summon[Parser[Long]].parse("bad").left.exists(_.msg == "'bad' is not Long"))
    }

    test("Parser[Double] — парсит Double") {
      val result = summon[Parser[Double]].parse(" 3.5 ")

      assert(result.exists(_ == 3.5))
      assert(summon[Parser[Double]].parse("NaN? ").isLeft)
    }

    test("Parser[String] preserves the source fragment") {
      assert(summon[Parser[String]].parse("  hello  ") == Right("  hello  "))
    }

    test("Parser.trimmed trims explicitly") {
      assert(summon[Parser[String]].trimmed.parse("  hello  ") == Right("hello"))
    }

    test("Parser[BigInt] — парсит большие числа") {
      val big = BigInt("123456789012345678901234567890")

      assert(summon[Parser[BigInt]].parse(big.toString) == Right(big))
      assert(summon[Parser[BigInt]].parse("not-bigint").left.exists(_.msg == "'not-bigint' is not BigInt"))
    }

    test("Parser[Boolean] — поддерживает true/false и 1/0") {
      val parser = summon[Parser[Boolean]]

      assert(parser.parse("true") == Right(true))
      assert(parser.parse("FALSE") == Right(false))
      assert(parser.parse("1") == Right(true))
      assert(parser.parse("0") == Right(false))
      assert(parser.parse("yes").left.exists(_.msg == "'yes' is not Boolean"))
    }

    test("Parser[Char] — парсит ровно один символ") {
      val parser = summon[Parser[Char]]

      assert(parser.parse(" a ") == Right('a'))
      assert(parser.parse("abc").left.exists(_.msg == "'abc' is not Char"))
      assert(parser.parse("").left.exists(_.msg == "Char on empty string"))
    }

    test("Parser.charHead — берёт первый символ непустой строки") {
      val parser = Parser.charHead

      assert(parser.parse("abc") == Right('a'))
      assert(parser.parse("").left.exists(_.msg == "Char on empty string"))
    }

    // ======================================================================
    // Parser combinators
    // ======================================================================
    test("Parser.map — преобразует успешный результат") {
      val parser = summon[Parser[Int]].map(_ * 2)

      assert(parser.parse("21") == Right(42))
    }

    test("Parser.flatMap — продолжает вычисление, которое может завершиться ошибкой") {
      val parser = summon[Parser[Int]].flatMap: value =>
        Either.cond(value > 0, value * 2, ParserError("must be positive"))

      assert(parser.parse("21") == Right(42))
      assert(parser.parse("-1") == Left(ParserError("must be positive")))
      assert(parser.parse("bad").left.exists(_.msg == "'bad' is not Int"))
    }

    test("Parser.sequence — собирает результаты и останавливается на первой ошибке") {
      val error = ParserError("bad")
      val parsed = Parser.sequence(List(Right(1), Left(error), Right(3)))

      assert(parsed == Left(error))
    }

    test("Parser.traverse — применяет функцию ко всем значениям") {
      val parsed = Parser.traverse(List("1", "2", "3"))(summon[Parser[Int]].parse)

      assert(parsed == Right(List(1, 2, 3)))
    }

    test("Parser.or / | — использует fallback если первый парсер не подошёл") {
      val intOrStringLength: Parser[Int] = summon[Parser[Int]] | summon[Parser[String]].map(_.length)

      assert(intOrStringLength.parse("42") == Right(42))
      assert(intOrStringLength.parse("abc") == Right(3))
    }

    // ======================================================================
    // lines / blocks / splitSeq / matchedSeq
    // ======================================================================
    test("Parser.lines — парсит непустые строки и добавляет path при ошибке") {
      val parsed = Parser.nonEmptyLines[Int].parse("1\n 2\n\n bad\n4")

      assert(parsed.left.exists(error => error.path == "Line[3]" && error.msg == "'bad' is not Int"))
    }

    test("Parser.lines supports CRLF while leaf parsers handle whitespace") {
      val parsed = Parser.lines[Int].parse("1\r\n 2 \r\n3")

      assert(parsed == Right(List(1, 2, 3)))
    }

    test("Parser.blocks — разделяет текст по пустой строке") {
      val parsed = Parser.blocks[String].parse("alpha\nline\n\n beta \n\n gamma")

      assert(parsed == Right(List("alpha\nline", " beta ", " gamma")))
    }

    test("Parser.linesAs builds a product from physical lines") {
      val parsed = Parser.linesAs[Point].parse("3\n5")

      assert(parsed == Right(Point(3, 5)))
    }

    test("Parser.nonEmptyLinesAs preserves original line index in error path") {
      val parsed = Parser.nonEmptyLinesAs[Point].parse("\n3\nbad")

      assert(parsed.left.exists(error => error.path == "Line[2].y" && error.msg == "'bad' is not Int"))
    }

    test("Parser.blocksAs builds a product from heterogeneous blocks") {
      given Parser[List[Int]] = Parser.lines[Int]

      val parsed = Parser.blocksAs[BlockInput].parse("1\n2\n\nlabel")

      assert(parsed == Right(BlockInput(List(1, 2), "label")))
    }

    test("Parser.blocksAs keeps block, field, and nested parser path") {
      given Parser[List[Int]] = Parser.lines[Int]

      val parsed = Parser.blocksAs[BlockInput].parse("1\nbad\n\nlabel")

      assert(parsed.left.exists(error => error.path == "Block[0].numbers.Line[1]" && error.msg == "'bad' is not Int"))
    }

    test("Parser.splitSeq — фильтрует пустые токены по умолчанию") {
      val parsed = Parser.splitSeq[Int](",").parse("1, 2,, 3")

      assert(parsed == Right(List(1, 2, 3)))
    }

    test("Parser.splitSeq — keepEmpty сохраняет пустые токены") {
      val parsed = Parser.splitSeq[String](",", keepEmpty = true).parse("a,, b")

      assert(parsed == Right(List("a", "", " b")))
    }

    test("Parser.splitSeq — keepEmpty сохраняет хвостовые пустые токены") {
      val parsed = Parser.splitSeq[String](",", keepEmpty = true).parse("a,, b,")

      assert(parsed == Right(List("a", "", " b", "")))
    }

    test("Parser.splitSeq — добавляет Split path при ошибке") {
      val parsed = Parser.splitSeq[Int](",").parse("1, bad, 3")

      assert(parsed.left.exists(error => error.path == "Split[1]" && error.msg == "'bad' is not Int"))
    }

    test("Parser.matchedSeq — парсит все regex-совпадения") {
      val parsed = Parser.matchedSeq[Int](NumberRegex).parse("x=-10, y=20, z=5")

      assert(parsed == Right(List(-10, 20, 5)))
    }

    test("Parser.matchedSeq — добавляет Match path при ошибке") {
      given Parser[String] = s => Left(ParserError(s"bad '$s'"))

      val parsed = Parser.matchedSeq[String]("[a-z]+".r).parse("aa bb")

      assert(parsed.left.exists(error => error.path == "Match[0]" && error.msg == "bad 'aa'"))
    }

    // ======================================================================
    // splitAs / matchedAs
    // ======================================================================
    test("Parser.splitAs — собирает case class из разделённых полей") {
      val parsed = Parser.splitAs[Point](",").parse("3, 5")

      assert(parsed == Right(Point(3, 5)))
    }

    test("Parser.splitAs — собирает tuple из разделённых полей") {
      val parsed = Parser.splitAs[(Long, Long)]("-").parse("10-25")

      assert(parsed == Right(10L -> 25L))
    }

    test("Parser.splitAs — добавляет имя поля в path при ошибке") {
      val parsed = Parser.splitAs[Point](",").parse("3, nope")

      assert(parsed.left.exists(error => error.path == "y" && error.msg == "'nope' is not Int"))
    }

    test("Parser.splitAs — сообщает Missing field") {
      val parsed = Parser.splitAs[Point](",").parse("3")

      assert(parsed.left.exists(error => error.path == "y" && error.msg == "Missing field 'y'"))
    }

    test("Parser.splitAs — не пропускает пустые поля") {
      val parsed = Parser.splitAs[MaybeName](",").parse(", 7")

      assert(parsed == Right(MaybeName("", 7)))
    }

    test("Parser.splitAs preserves whitespace in String fields") {
      val parsed = Parser.splitAs[MaybeName](",").parse(" apple , 7")

      assert(parsed == Right(MaybeName(" apple ", 7)))
    }

    test("Parser.splitAs — сохраняет хвостовое пустое поле") {
      val parsed = Parser.splitAs[MaybeName](",").parse("apple,")

      assert(parsed.left.exists(error => error.path == "count" && error.msg == "'' is not Int"))
    }

    test("Parser.matchedAs — собирает case class из regex-групп") {
      val parsed = Parser.matchedAs[Player](PlayerRegex).parse("player=Alex; score=9001; active=true")

      assert(parsed == Right(Player("Alex", 9001L, true)))
    }

    test("Parser.matchedAs — собирает tuple из regex-групп") {
      val parsed = Parser.matchedAs[(String, Int)]("""([a-z]+):(\d+)""".r).parse("ore:42")

      assert(parsed == Right("ore" -> 42))
    }

    test("Parser.matchedAs — возвращает ошибку если regex не совпал") {
      val parsed = Parser.matchedAs[Player](PlayerRegex).parse("not a player")

      assert(parsed.left.exists(_.msg == "Regex did not match input"))
    }

    test("Parser.matchedAs requires explicit trimming") {
      val parser = Parser.matchedAs[(String, Int)]("""([a-z]+):(\d+)""".r)

      assert(parser.parse(" ore:42 ").isLeft)
      assert(parser.trimmed.parse(" ore:42 ") == Right("ore" -> 42))
    }

    test("Parser.matchedAs — добавляет имя поля в path при ошибке группы") {
      val regex = "player=(\\w+); score=(bad); active=(true)".r
      val parsed = Parser.matchedAs[Player](regex).parse("player=Alex; score=bad; active=true")

      assert(parsed.left.exists(error => error.path == "score" && error.msg == "'bad' is not Long"))
    }

    // ======================================================================
    // Numeric extractors
    // ======================================================================
    test("Parser.ints — вытаскивает все Int из грязного текста") {
      val parsed = Parser.ints.parse("x=-10, y=20, ignored=abc, z=0")

      assert(parsed == Right(List(-10, 20, 0)))
    }

    test("Parser.longs — вытаскивает все Long из грязного текста") {
      val parsed = Parser.longs.parse("a=1234567890123 b=-5 c=42")

      assert(parsed == Right(List(1234567890123L, -5L, 42L)))
    }
  }
end ParserTest
