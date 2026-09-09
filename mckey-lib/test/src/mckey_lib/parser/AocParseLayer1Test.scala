package mckey_lib.parser

import utest.*

object AocParseLayer1Test extends TestSuite:

  @fmt("{cnt} {color}")
  case class Cube(cnt: Int, color: Word) derives Parse

  @fmt("{cubes:, }")
  case class Round(cubes: List[Cube]) derives Parse

  @fmt("Game {id}: {rounds:; }")
  case class Game(id: Int, rounds: List[Round]) derives Parse

  @fmt("{center}){sat}")
  case class Orbit(center: Word, sat: Word) derives Parse

  @fmt("{from}-{to}")
  case class Range(from: Int, to: Int) derives Parse

  @fmt("Card ~{id}: {win:hws} | {you:hws}")
  case class Card(id: Int, win: List[Int], you: List[Int]) derives Parse

  @fmt("{vals:,}")
  case class Csv(vals: List[Int]) derives Parse

  @fmt("{from}-to-{to} map:")
  case class MapHeader(from: Word, to: Word) derives Parse

  @fmt("{{{inner}}}")
  case class Braced(inner: Int) derives Parse

  case class HexId(value: String)
  object HexId:
    given Parse[HexId] = Parse.regex("[0-9a-fA-F]+".r, "hex id").map(HexId(_))

  @fmt("{id} {n}")
  case class HexNode(id: HexId, n: Int) derives Parse

  enum Color derives Parse:
    case Red, Green, Blue

  enum Cmd derives Parse:
    @fmt("toggle x={x}, y={y}")
    case Toggle(x: Int, y: Int)
    @fmt("turn on x={xStart}..{xEnd}, y={yStart}..{yEnd}")
    case TurnOn(xStart: Int, xEnd: Int, yStart: Int, yEnd: Int)

  enum Move derives Parse:
    @fmt("move from {a} to {b}")
    case FromTo(a: Int, b: Int)
    @fmt("move {x}")
    case Step(x: Int)

  enum Ping derives Parse:
    case Ping, Pong

  enum Token derives Parse:
    @fmt("mul({x},{y})")
    case Mul(x: Int, y: Int)
    @fmt("don't()")
    case Disable
    @fmt("do()")
    case Enable

  enum Turn derives Parse:
    @fmt("{n}L")
    case Left(n: Int)
    @fmt("{n}R")
    case Right(n: Int)

  enum Box derives Parse:
    @fmt("{n}")
    case N(n: Int)

  enum Payload derives Parse:
    @fmt("{xs:,}")
    case Nums(xs: List[Int])
    @fmt("none")
    case None

  case class Id(value: String)
  object Id:
    given Parse[Id] = summon[Parse[Word]].map(w => Id(w.value))

  val tests = Tests {

    test("Cube / Round / Game (2023/02)") {
      val cube = summon[Parse[Cube]].parse("3 blue")
      assert(cube == Right(Cube(3, Word("blue"))))

      val round = summon[Parse[Round]].parse("1 red, 2 green, 3 blue")
      assert(
        round == Right(
          Round(List(Cube(1, Word("red")), Cube(2, Word("green")), Cube(3, Word("blue"))))
        )
      )

      val game = summon[Parse[Game]].parse(
        "Game 1: 3 blue, 4 red; 1 red, 2 green, 6 blue"
      )
      assert(game.isRight)
      val g = game.toOption.get
      assert(g.id == 1)
      assert(g.rounds.size == 2)
      assert(g.rounds.head.cubes.map(_.color.value) == List("blue", "red"))
    }

    test("domain regex leaf in @fmt") {
      assert(summon[Parse[HexNode]].parse("ab 12") == Right(HexNode(HexId("ab"), 12)))
      assert(summon[Parse[HexNode]].parse("zz 12").isLeft)
    }

    test("Orbit without regex escaping") {
      assert(
        summon[Parse[Orbit]].parse("COM)B") == Right(Orbit(Word("COM"), Word("B")))
      )
    }

    test("Range") {
      assert(summon[Parse[Range]].parse("10-25") == Right(Range(10, 25)))
      assert(summon[Parse[Range]].parse("-3-4") == Right(Range(-3, 4)))
      assert(summon[Parse[Range]].parse("-3--4") == Right(Range(-3, -4)))
    }

    test("Card with ~ and two List[Int] fields with :sep") {
      val p = summon[Parse[Card]]
      val card = p.parse("Card  1: 41 48 83 86 17 | 83 86  6 31 17  9 48 53")
      assert(card.isRight)
      val c = card.toOption.get
      assert(c.id == 1)
      assert(c.win == List(41, 48, 83, 86, 17))
      assert(c.you == List(83, 86, 6, 31, 17, 9, 48, 53))
    }

    test("{vals:,} on a collection field") {
      assert(summon[Parse[Csv]].parse("1,2,3") == Right(Csv(List(1, 2, 3))))
      assert(summon[Parse[Csv]].parse("1, 2, 3").isLeft)
    }

    test("{vals:comma} pads optional spaces around commas") {
      @fmt("{vals:comma}")
      case class Padded(vals: List[Int]) derives Parse
      assert(summon[Parse[Padded]].parse("1,2,3") == Right(Padded(List(1, 2, 3))))
      assert(summon[Parse[Padded]].parse("1, 2, 3") == Right(Padded(List(1, 2, 3))))
      assert(summon[Parse[Padded]].parse("1,,3").isLeft)
    }

    test("MapHeader with embedded literals") {
      assert(
        summon[Parse[MapHeader]].parse("seed-to-soil map:") ==
          Right(MapHeader(Word("seed"), Word("soil")))
      )
    }

    test("literal braces via {{ }}") {
      assert(summon[Parse[Braced]].parse("{42}") == Right(Braced(42)))
    }

    test("List[Game] via Layer 1 over Layer 2") {
      val input =
        """Game 1: 3 blue, 4 red; 1 red, 2 green
          |Game 2: 1 blue, 2 green""".stripMargin
      val games = summon[Parse[List[Game]]].parse(input)
      assert(games.map(_.map(_.id)) == Right(List(1, 2)))
    }

    test("field error path includes name") {
      val err = summon[Parse[Cube]].parse("xx blue").swap.toOption.get
      assert(err.path.contains("cnt") || err.toString.contains("cnt"))
    }

    test("nested collection path is rounds[i].cubes[j].cnt") {
      val err = summon[Parse[Game]]
        .parse("Game 1: 3 blue, 4 red; 1 red, xx green")
        .swap
        .toOption
        .get
      assert(err.path == "rounds[1].cubes[1].cnt")
    }

    test("{a} {b} requires the template space, not a tab") {
      @fmt("{a} {b}")
      case class Pair(a: Int, b: Int) derives Parse
      assert(summon[Parse[Pair]].parse("1 2") == Right(Pair(1, 2)))
      assert(summon[Parse[Pair]].parse("1\t2").isLeft)
    }

    test("quoted \\\\n spec splits lines") {
      @fmt("{rows:'\\n'}")
      case class Sheet(rows: List[Line]) derives Parse
      assert(
        summon[Parse[Sheet]].parse("a\nb").map(_.rows.map(_.value)) ==
          Right(List("a", "b"))
      )
    }

    test("single-field case class derives Parse without @fmt") {
      case class Wrap(n: Int) derives Parse
      assert(summon[Parse[Wrap]].parse("42") == Right(Wrap(42)))
    }

    test("blank-line collection via {items:\\n\\n}") {
      @fmt("A: {a}\nB: {b}")
      case class Rec(a: Int, b: Int) derives Parse

      @fmt("{items:blocks}")
      case class Recs(items: List[Rec]) derives Parse

      val two = summon[Parse[Recs]].parse("A: 1\nB: 2\n\nA: 3\nB: 4")
      assert(two == Right(Recs(List(Rec(1, 2), Rec(3, 4)))))

      val one = summon[Parse[Recs]].parse("A: 1\nB: 2")
      assert(one == Right(Recs(List(Rec(1, 2)))))
    }

    test("{rows:\\n} keeps Line trailing spaces") {
      @fmt("{rows:\n}")
      case class Sheet(rows: List[Line]) derives Parse

      val parsed = summon[Parse[Sheet]].parse("12 3\n 4 5\n+  *  ")
      assert(parsed.map(_.rows.map(_.value)) == Right(List("12 3", " 4 5", "+  *  ")))

      val withBlank = summon[Parse[Sheet]].parse("12 3\n\n 4 5")
      assert(withBlank.map(_.rows.map(_.value)) == Right(List("12 3", "", " 4 5")))
    }

    test("{vals:,} does not swallow an empty CSV field") {
      assert(summon[Parse[Csv]].parse("1,,3").isLeft)
    }

    test("{dir}{count} glued segment without given Parse") {
      import mckey_lib.geometry.grid.Dir

      @fmt("{dir}{count}")
      case class Seg(dir: Dir, count: Int) derives Parse

      assert(summon[Parse[Seg]].parse("R8") == Right(Seg(Dir.E, 8)))
      assert(summon[Parse[Seg]].parse("U12") == Right(Seg(Dir.N, 12)))

      @fmt("{dir} {dist}")
      case class Spaced(dir: Dir, dist: Int) derives Parse
      assert(summon[Parse[Spaced]].parse("R 4") == Right(Spaced(Dir.E, 4)))
    }

    test("{items:\\n\\n} on CRLF input") {
      @fmt("A: {a}\nB: {b}")
      case class Rec(a: Int, b: Int) derives Parse

      @fmt("{items:blocks}")
      case class Recs(items: List[Rec]) derives Parse

      val two = summon[Parse[Recs]].parse("A: 1\r\nB: 2\r\n\r\nA: 3\r\nB: 4")
      assert(two == Right(Recs(List(Rec(1, 2), Rec(3, 4)))))
    }

    test("{path:glued} parses directions and skips whitespace") {
      import mckey_lib.geometry.grid.Dir

      @fmt("{maze}\n\n{path:glued}")
      case class DirPath(maze: Word, path: Array[Dir]) derives Parse

      val dirs = summon[Parse[DirPath]].parse("ab\n\n<v\n>>")
      assert(dirs.map(_.path.toList) == Right(List(Dir.W, Dir.S, Dir.E, Dir.E)))
    }

    test("{path:glued} rejects unknown characters with ParseError") {
      import mckey_lib.geometry.grid.Dir

      @fmt("{path:glued}")
      case class Moves(path: List[Dir]) derives Parse

      val err = summon[Parse[Moves]].parse("^X>").swap.toOption.get
      assert(err.message.contains("expected direction"))
      assert(err.col == 2)
      assert(err.toString.contains("^"))
    }

    test("named hws spec splits on horizontal whitespace") {
      @fmt("{xs:hws}")
      case class Xs(xs: List[Int]) derives Parse
      assert(summon[Parse[Xs]].parse("1  2  3") == Right(Xs(List(1, 2, 3))))
    }

    test("literal tilde is written ~~") {
      @fmt("x~~{n}")
      case class Tilde(n: Int) derives Parse
      assert(summon[Parse[Tilde]].parse("x~7") == Right(Tilde(7)))
    }

    test("Parse[Grid[Char]] field keeps newlines and rejects ragged rows") {
      import mckey_lib.grid.{CharGrid, Grid}

      @fmt("maze:\n\n{maze}")
      case class Maze(maze: Grid[Char]) derives Parse

      val ok = summon[Parse[Maze]].parse("maze:\n\n#.#\n..#\n#..")
      assert(ok.map(_.maze) == Right(CharGrid.fromLines(Seq("#.#", "..#", "#.."))))

      val ragged = summon[Parse[Maze]].parse("maze:\n\n#.#\n.#\n#..").swap.toOption.get
      assert(ragged.message.contains("ragged"))
      assert(ragged.line == 4)
    }

    test("two-section input uses explicit collection specs") {
      @fmt("{ranges:line}\n\n{ids:line}")
      case class Input(ranges: List[Range], ids: List[Long]) derives Parse

      val parsed = summon[Parse[Input]].parse("1-2\n3-4\n\n10\n20")
      assert(parsed == Right(Input(List(Range(1, 2), Range(3, 4)), List(10L, 20L))))
    }

    test("enum singleton derivation") {
      assert(summon[Parse[Color]].parse("red") == Right(Color.Red))
      assert(summon[Parse[Color]].parse("GREEN") == Right(Color.Green))
      assert(summon[Parse[Color]].parse("G").isLeft)
      assert(
        summon[Parse[List[Color]]].parse("Red Green Blue") ==
          Right(List(Color.Red, Color.Green, Color.Blue))
      )
    }

    test("enum product cases via @fmt") {
      assert(summon[Parse[Cmd]].parse("toggle x=10, y=20") == Right(Cmd.Toggle(10, 20)))
      assert(
        summon[Parse[Cmd]].parse("turn on x=5..12, y=9..10") ==
          Right(Cmd.TurnOn(5, 12, 9, 10))
      )
      val lines = summon[Parse[List[Cmd]]].parse("toggle x=1, y=2\nturn on x=0..1, y=0..1")
      assert(lines.map(_.head) == Right(Cmd.Toggle(1, 2)))
    }

    test("enum keeps the furthest inner error") {
      val inner = summon[Parse[Cmd]].parse("toggle x=12, y=oops").swap.toOption.get
      assert(inner.message.contains("Int"))
      assert(!inner.message.contains("Toggle |"))
      assert(inner.path.contains("y"))
      assert(inner.col > 1)
      val miss = summon[Parse[Cmd]].parse("xyz").swap.toOption.get
      assert(miss.message.contains("Toggle"))
      assert(miss.col == 1)
    }

    test("enum overlapping prefixes rewind between cases") {
      assert(summon[Parse[Move]].parse("move 5") == Right(Move.Step(5)))
      assert(summon[Parse[Move]].parse("move from 1 to 2") == Right(Move.FromTo(1, 2)))
    }

    test("zero-field enum singleton") {
      assert(summon[Parse[Ping]].parse("ping") == Right(Ping.Ping))
      assert(summon[Parse[Ping]].parse("pong") == Right(Ping.Pong))
      assert(summon[Parse[Ping]].parse("P").isLeft)
    }

    test("unbounded field without a literal boundary is a compile error") {
      val glued = compiletime.testing.typeCheckErrors(
        """
          import mckey_lib.parser.{Parse, Word, fmt}
          @fmt("{left}{right}")
          case class Pair(left: Word, right: Word) derives Parse
        """
      )
      assert(glued.exists(_.message.contains("literal boundary")))
      val tilde = compiletime.testing.typeCheckErrors(
        """
          import mckey_lib.parser.{Parse, Word, fmt}
          @fmt("{text}~:{n}")
          case class Soft(text: Word, n: Int) derives Parse
        """
      )
      assert(tilde.exists(_.message.contains("not ~")) || tilde.exists(_.message.contains("literal")))
    }

    test("enum singleton @fmt matches the template, not the case name") {
      assert(summon[Parse[Token]].parse("mul(2,4)") == Right(Token.Mul(2, 4)))
      assert(summon[Parse[Token]].parse("do()") == Right(Token.Enable))
      assert(summon[Parse[Token]].parse("don't()") == Right(Token.Disable))
      assert(summon[Parse[Token]].parse("Enable").isLeft)
      val noisy = Parse.extract[Token]("""mul\(\d{1,3},\d{1,3}\)|do\(\)|don't\(\)""".r)
      assert(
        noisy.parse("xmul(2,4)%don't()_mul(5,5)do()?mul(8,5)") ==
          Right(List(Token.Mul(2, 4), Token.Disable, Token.Mul(5, 5), Token.Enable, Token.Mul(8, 5)))
      )
    }

    test("Boolean before punctuation isolates to the literal") {
      @fmt("{flag},{n}")
      case class BoolEntry(flag: Boolean, n: Int) derives Parse
      assert(summon[Parse[BoolEntry]].parse("true,1") == Right(BoolEntry(true, 1)))
      assert(summon[Parse[BoolEntry]].parse("false,0") == Right(BoolEntry(false, 0)))
    }

    test("derived enum before punctuation isolates to the literal") {
      @fmt("{color},{n}")
      case class Colored(color: Color, n: Int) derives Parse
      assert(summon[Parse[Colored]].parse("Red,1") == Right(Colored(Color.Red, 1)))
    }

    test("Word wrapper is not treated as SelfDelimited") {
      @fmt("{id}:{n}")
      case class Entry(id: Id, n: Int) derives Parse
      assert(summon[Parse[Entry]].parse("abc:42") == Right(Entry(Id("abc"), 42)))
      assert(summon[Parse[Entry]].parse("abc:42").map(_.id.value) == Right("abc"))
    }

    test("enum merges same-offset errors and keeps overflow committed") {
      val miss = summon[Parse[Turn]].parse("12X").swap.toOption.get
      assert(miss.message.contains("one of"))
      assert(miss.col == 3)

      val overflow = "2147483648"
      val c = Cursor(overflow)
      assert(summon[Parse[Box]].parseFrom(c).isLeft)
      assert(c.absolutePos == overflow.length)
      val err = summon[Parse[Box]].parse(overflow).swap.toOption.get
      assert(err.col == 1)
      assert(err.message.contains("Int"))
    }

    test("malformed collection inside an enum case is committed for public |") {
      val inner = summon[Parse[Payload]].parse("1,2,x").swap.toOption.get
      assert(inner.message.contains("Int"))
      assert(inner.col == 5)
      assert(inner.committed)
      val c = Cursor("1,2,x")
      val recovered = summon[Parse[Payload]] | Parse.pure(Payload.None)
      assert(recovered.parseFrom(c).isLeft)
      assert(c.absolutePos == 0)
      val viaAttempt = summon[Parse[Payload]].attempt | Parse.pure(Payload.None)
      assert(viaAttempt.parseFrom(Cursor("1,2,x")) == Right(Payload.None))
    }

    test("multiline @fmt stripMargin is opt-in") {
      @fmt("""
        |X+{x}
        |""", margin = true)
      case class Ax(x: Int) derives Parse
      assert(summon[Parse[Ax]].parse("X+3") == Right(Ax(3)))

      val missing = compiletime.testing.typeCheckErrors(
        """
          import mckey_lib.parser.{Parse, fmt}
          @fmt("X+{x}", margin = true)
          case class Bad(x: Int) derives Parse
        """
      )
      assert(missing.exists(_.message.contains("margin")))
    }

    test("Dir next to Int is not a conflicting numeric pair") {
      import mckey_lib.geometry.grid.Dir
      @fmt("{dir}{count}")
      case class Segment(dir: Dir, count: Int) derives Parse
      assert(summon[Parse[Segment]].parse("R8") == Right(Segment(Dir.E, 8)))
    }

    test("empty singleton enum template is a compile error") {
      val empty = compiletime.testing.typeCheckErrors(
        """
          import mckey_lib.parser.{Parse, fmt}
          enum E derives Parse:
            @fmt("")
            case Empty
        """
      )
      assert(empty.exists(_.message.contains("literal character")))
    }

    test("zero-field product enum cases are rejected") {
      val ping = compiletime.testing.typeCheckErrors(
        """
          import mckey_lib.parser.Parse
          enum E derives Parse:
            case Ping()
        """
      )
      assert(ping.exists(_.message.contains("Ping()")) || ping.exists(_.message.contains("singleton")))
    }

    test("SelfDelimited is present for numeric leaves, Dir, and Pos") {
      import mckey_lib.geometry.grid.{Dir, Pos, Pos3D}
      summon[SelfDelimited[Int]]
      summon[SelfDelimited[Long]]
      summon[SelfDelimited[Double]]
      summon[SelfDelimited[Dir]]
      summon[SelfDelimited[Pos]]
      summon[SelfDelimited[Pos3D]]
      val missingBool = compiletime.testing.typeCheckErrors(
        "summon[mckey_lib.parser.SelfDelimited[Boolean]]"
      )
      val missingWord = compiletime.testing.typeCheckErrors(
        "summon[mckey_lib.parser.SelfDelimited[mckey_lib.parser.Word]]"
      )
      assert(missingBool.nonEmpty)
      assert(missingWord.nonEmpty)
    }

    test("adjacent Int fields are greedy, not split") {
      @fmt("{a}{b}")
      case class Pair(a: Int, b: Int) derives Parse
      val err = summon[Parse[Pair]].parse("12").swap.toOption.get
      assert(err.message.contains("Int"))
      assert(summon[Parse[Pair]].parse("1 2").isLeft)

      @fmt("{digits}{n}")
      case class Dig(digits: Digits, n: Int) derives Parse
      assert(summon[Parse[Dig]].parse("12").isLeft)

      @fmt("{bits}{n}")
      case class Packed(bits: Bits, n: Int) derives Parse
      assert(summon[Parse[Packed]].parse("10").isLeft)
      assert(summon[Parse[Packed]].parse("#.4") == Right(Packed(Bits(List(true, false)), 4)))
    }

    test("double-quoted separator spec is accepted") {
      @fmt("""{xs:","}""")
      case class Dq(xs: List[Int]) derives Parse
      assert(summon[Parse[Dq]].parse("1,2,3") == Right(Dq(List(1, 2, 3))))
    }

    test("quoted brace separator is a field closer, not a template closer") {
      @fmt("{xs:'}'}")
      case class Closed(xs: List[Int]) derives Parse
      assert(summon[Parse[Closed]].parse("1}2}3") == Right(Closed(List(1, 2, 3))))

      @fmt("{xs:'{'}")
      case class Opened(xs: List[Int]) derives Parse
      assert(summon[Parse[Opened]].parse("1{2{3") == Right(Opened(List(1, 2, 3))))
    }

    test("nested error path skips the dot before an index") {
      val err = ParseError("bad").inField("value").inField("[2]").inField("rows").inField("[1]").inField("blocks")
      assert(err.path == "blocks[1].rows[2].value")
    }
  }
