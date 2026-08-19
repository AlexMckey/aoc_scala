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

  @fmt("Card ~{id}: {win: } | {you: }")
  case class Card(id: Int, win: List[Int], you: List[Int]) derives Parse

  @fmt("{vals:,}")
  case class Csv(vals: List[Int]) derives Parse

  @fmt("{from}-to-{to} map:")
  case class MapHeader(from: Word, to: Word) derives Parse

  @fmt("{{{inner}}}")
  case class Braced(inner: Int) derives Parse

  enum Color derives Parse:
    case Red, Green, Blue

  enum Cmd derives Parse:
    @fmt("toggle x={x}, y={y}")
    case Toggle(x: Int, y: Int)
    @fmt("turn on x={xStart}..{xEnd}, y={yStart}..{yEnd}")
    case TurnOn(xStart: Int, xEnd: Int, yStart: Int, yEnd: Int)

  enum Move derives Parse:
    @fmt("move {x}")
    case Step(x: Int)
    @fmt("move from {a} to {b}")
    case FromTo(a: Int, b: Int)

  enum Ping derives Parse:
    case Ping, Pong

  enum Token derives Parse:
    @fmt("mul({x},{y})")
    case Mul(x: Int, y: Int)
    @fmt("don't()")
    case Disable
    @fmt("do()")
    case Enable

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

    test("Orbit without regex escaping") {
      assert(
        summon[Parse[Orbit]].parse("COM)B") == Right(Orbit(Word("COM"), Word("B")))
      )
    }

    test("Range") {
      assert(summon[Parse[Range]].parse("10-25") == Right(Range(10, 25)))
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

    test("single-field case class derives Parse without @fmt") {
      case class Wrap(n: Int) derives Parse
      assert(summon[Parse[Wrap]].parse("42") == Right(Wrap(42)))
    }

    test("blank-line collection via {items:\\n\\n}") {
      @fmt("A: {a}\nB: {b}")
      case class Rec(a: Int, b: Int) derives Parse

      @fmt("{items:\n\n}")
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
    }

    test("{items:\\n\\n} on CRLF input") {
      @fmt("A: {a}\nB: {b}")
      case class Rec(a: Int, b: Int) derives Parse

      @fmt("{items:\n\n}")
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

    test("named ws spec matches a space after the colon") {
      @fmt("{xs:ws}")
      case class Xs(xs: List[Int]) derives Parse
      assert(summon[Parse[Xs]].parse("1  2\n3") == Right(Xs(List(1, 2, 3))))
    }

    test("optional field {name?}") {
      @fmt("value {n}~{unit?}")
      case class Qty(n: Int, unit: Option[Word]) derives Parse

      assert(summon[Parse[Qty]].parse("value 5") == Right(Qty(5, None)))
      assert(summon[Parse[Qty]].parse("value 5 km") == Right(Qty(5, Some(Word("km")))))
    }

    test("optional field after a consumed literal") {
      @fmt("{from}-{to?}")
      case class MaybeRange(from: Int, to: Option[Int]) derives Parse

      assert(summon[Parse[MaybeRange]].parse("10-25") == Right(MaybeRange(10, Some(25))))
      assert(summon[Parse[MaybeRange]].parse("10-") == Right(MaybeRange(10, None)))
    }

    test("optional field when only spaces remain") {
      @fmt("value {n}~{unit?}")
      case class Qty(n: Int, unit: Option[Word]) derives Parse

      assert(summon[Parse[Qty]].parse("value 5   ") == Right(Qty(5, None)))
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

    test("two-section input uses the ladder on each window") {
      @fmt("{ranges}\n\n{ids}")
      case class Input(ranges: List[Range], ids: List[Long]) derives Parse

      val parsed = summon[Parse[Input]].parse("1-2\n3-4\n\n10\n20")
      assert(parsed == Right(Input(List(Range(1, 2), Range(3, 4)), List(10L, 20L))))
    }

    test("enum singleton derivation") {
      assert(summon[Parse[Color]].parse("red") == Right(Color.Red))
      assert(summon[Parse[Color]].parse("G") == Right(Color.Green))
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

    test("enum overlapping prefixes rewind between cases") {
      assert(summon[Parse[Move]].parse("move 5") == Right(Move.Step(5)))
      assert(summon[Parse[Move]].parse("move from 1 to 2") == Right(Move.FromTo(1, 2)))
    }

    test("zero-field enum singleton") {
      assert(summon[Parse[Ping]].parse("ping") == Right(Ping.Ping))
      assert(summon[Parse[Ping]].parse("pong") == Right(Ping.Pong))
      assert(summon[Parse[Ping]].parse("P").isLeft)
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
  }
