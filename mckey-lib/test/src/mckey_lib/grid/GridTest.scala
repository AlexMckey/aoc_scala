package mckey_lib.grid

import mckey_lib.geometry.grid.*
import mckey_lib.parser.Parse
import utest.*

object GridTest extends TestSuite:

  private val grid = CharGrid.fromLines(Seq("abc", "def"))

  val tests = Tests:

    test("construction and dimensions"):
      assert(grid.width == 3)
      assert(grid.height == 2)
      assert(grid.dimensions == Pos(3, 2))
      assert(grid.area == 6)
      assert(grid.bounds == Box(Pos.Zero, Pos(2, 1)))
      assert(grid.nonEmpty)
      assert(!grid.isEmpty)

      val empty = Grid.empty[Int]
      assert(empty.width == 0)
      assert(empty.height == 0)
      assert(empty.area == 0)
      assert(empty.bounds == Box.Empty)
      assert(empty.isEmpty)
      assert(empty.toString.isEmpty)

    test("constructors validate shape and size"):
      assert(Grid(Seq(Seq(1, 2), Seq(3, 4))) == Grid.fromValues(2, 2, Seq(1, 2, 3, 4)))
      assert(Grid.fromRows(Seq(Seq.empty[Int], Seq.empty[Int])) == Grid.empty[Int])
      assertThrows[IllegalArgumentException](Grid.fromRows(Seq(Seq(1), Seq(2, 3))))
      assertThrows[IllegalArgumentException](Grid.fromValues(2, 2, Seq(1, 2, 3)))
      assertThrows[IllegalArgumentException](Grid.fill(0, 2)(0))
      assertThrows[IllegalArgumentException](Grid.tabulate(-1, 2)(_ => 0))

    test("access and updates"):
      assert(grid(Pos(1, 0)) == 'b')
      assert(grid.get(Pos(2, 1)).contains('f'))
      assert(grid.get(Pos(-1, 0)).isEmpty)
      assert(grid.getOrElse(Pos(9, 9), 'x') == 'x')
      assert(grid.contains(Pos.Zero))
      assert(!grid.contains(Pos(3, 0)))
      assertThrows[IndexOutOfBoundsException](grid(Pos(3, 0)))
      assert(grid.applyUnsafe(Pos(1, 0)) == 'b')

      assert(grid.updated(Pos(1, 0), 'X').asString == "aXc\ndef")
      assert(grid.updatedIfContains(Pos(3, 0), 'X') eq grid)
      assert(grid.updatedIfContains(Pos(1, 0), 'X').asString == "aXc\ndef")
      assert(grid.updatedAll(Seq.empty) eq grid)
      assert(
        grid.updatedAll(Seq(Pos(0, 0) -> 'X', Pos(0, 0) -> 'Y', Pos(2, 1) -> 'Z')).asString ==
          "Ybc\ndeZ"
      )
      assertThrows[IndexOutOfBoundsException](grid.updated(Pos(3, 0), 'X'))
      assertThrows[IndexOutOfBoundsException](
        grid.updatedAll(Seq(Pos.Zero -> 'X', Pos(3, 0) -> 'Y'))
      )

    test("row-major traversal"):
      assert(grid.iterator.toVector == Vector(
        Pos(0, 0) -> 'a',
        Pos(1, 0) -> 'b',
        Pos(2, 0) -> 'c',
        Pos(0, 1) -> 'd',
        Pos(1, 1) -> 'e',
        Pos(2, 1) -> 'f'
      ))
      assert(grid.allPos.toVector == grid.iterator.map(_._1).toVector)
      assert(grid.values.mkString == "abcdef")
      assert(grid.row(1) == Vector('d', 'e', 'f'))
      assert(grid.col(1) == Vector('b', 'e'))
      assert(grid.rows.toVector == Vector(Vector('a', 'b', 'c'), Vector('d', 'e', 'f')))
      assert(grid.cols.toVector == Vector(Vector('a', 'd'), Vector('b', 'e'), Vector('c', 'f')))
      assertThrows[IndexOutOfBoundsException](grid.row(2))
      assertThrows[IndexOutOfBoundsException](grid.col(-1))

    test("mapping and search"):
      assert(grid.map(_.toUpper).asString == "ABC\nDEF")
      assert(
        grid.mapPos((pos, char) => if pos.x == pos.y then char.toUpper else char).asString ==
          "Abc\ndEf"
      )
      assert(grid.count(_ >= 'd') == 3)
      assert(CharGrid.fromLines(Seq("aba")).countA('a') == 2)
      assert(grid.posWhere(_ >= 'd').contains(Pos(0, 1)))
      assert(grid.posWhere((pos, _) => pos.x == 2).contains(Pos(2, 0)))
      assert(grid.posOf('e').contains(Pos(1, 1)))
      assert(grid.posOf('x').isEmpty)
      assert(CharGrid.fromLines(Seq("aba")).allPosOf('a').toVector == Vector(Pos(0, 0), Pos(2, 0)))
      assert(grid.allPosWhere(_ >= 'e').toVector == Vector(Pos(1, 1), Pos(2, 1)))
      assert(grid.allPosWhere((pos, _) => pos.x == pos.y).toVector == Vector(Pos(0, 0), Pos(1, 1)))

    test("geometric transformations"):
      assert(grid.transpose.asString == "ad\nbe\ncf")
      assert(grid.rotCW().asString == "da\neb\nfc")
      assert(grid.rotCCW().asString == "cf\nbe\nad")
      assert(grid.rotCW(2).asString == "fed\ncba")
      assert(grid.rotCW(-1) == grid.rotCCW())
      assert(grid.flipX.asString == "cba\nfed")
      assert(grid.flipY.asString == "def\nabc")
      assert(grid.orientations.size == 8)
      assert(Grid.empty[Int].rotCW().isEmpty)

    test("neighbors"):
      val axis = grid.near(Dirs.Axis)()
      assert(axis(Pos.Zero) == Vector(Pos(1, 0), Pos(0, 1)))

      val onlyVowels = grid.near(Dirs.Axis): (g, _, next) =>
        "aeiou".contains(g(next))
      assert(onlyVowels(Pos(1, 0)) == Vector(Pos(1, 1), Pos(0, 0)))

    test("adjacent cells are available for BFS.components"):
      val values = Grid.fromRows(Seq(Seq(1, 2, 3)))
      val neighbors: mckey_lib.Neighbors[Pos] = pos =>
        values.near(Dirs.Axis): (_, _, next) =>
          (values(pos) - values(next)).abs <= 1
        .apply(pos)
      val components = mckey_lib.traverse.BFS.components(values.allPos.toSet)(neighbors)

      assert(components == List(Set(Pos(0, 0), Pos(1, 0), Pos(2, 0))))

    test("rendering"):
      assert(grid.mkString() == "abc\ndef")
      assert(grid.mkString(" ", " / ") == "a b c / d e f")
      assert(grid.render(_.toUpper.toString, "-", "|") == "A-B-C|D-E-F")
      assert(
        grid.renderPos((pos, char) => if pos == Pos(1, 0) then s"[$char]" else char.toString) ==
          "a[b]c\ndef"
      )
      assert(grid.toString == grid.asString)

    test("char pattern search"):
      val words = CharGrid.fromLines(Seq("XMAS", "SAMX"))
      assert(
        words.findPattern(4, "XMAS".r, Seq(Dir.E, Dir.W)).toVector ==
          Vector(Pos(0, 0), Pos(3, 1))
      )
      assertThrows[IllegalArgumentException](words.findPattern(0, "X".r).toVector)
      assertThrows[IllegalArgumentException](words.findPattern(1, "X".r, Seq(Dir.Stand)).toVector)

    test("Parse[CharGrid] reads a rectangular grid"):
      val parser = summon[Parse[CharGrid]]

      assert(parser.parse("ab\r\ncd") == Right(CharGrid.fromLines(Seq("ab", "cd"))))
      assert(parser.parse("") == Right(Grid.empty))

    test("Parse[Grid[Char]] reads a window and reports ragged rows"):
      val parser = summon[Parse[Grid[Char]]]
      assert(parser.parse("ab\ncd") == Right(CharGrid.fromLines(Seq("ab", "cd"))))
      assert(parser.parse("") == Right(Grid.empty))

      val err = parser.parse("ab\nc").swap.toOption.get
      assert(err.message.contains("ragged"))
      assert(err.line == 2)
      assert(err.col == 1)
