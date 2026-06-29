package mckey_lib.grid

import mckey_lib.geometry.grid.Pos
import utest.*

object ExtendedGridOpsTest extends TestSuite:

  private val grid = CharGrid.fromLines(Seq("abcd", "efgh", "ijkl", "mnop"))

  val tests = Tests:

    test("slice"):
      assert(grid.slice(Pos(1, 1), Pos(2, 2)).asString == "fg\njk")
      assertThrows[IllegalArgumentException](grid.slice(Pos(3, 3), Pos(2, 2)))
      assertThrows[IllegalArgumentException](grid.slice(Pos.Zero, Pos.Zero))

    test("windows"):
      val windows = grid.windows(3).toVector
      assert(windows.map(_._1) == Vector(Pos(0, 0), Pos(1, 0), Pos(0, 1), Pos(1, 1)))
      assert(windows.map(_._2.asString) == Vector(
        "abc\nefg\nijk",
        "bcd\nfgh\njkl",
        "efg\nijk\nmno",
        "fgh\njkl\nnop"
      ))
      assert(grid.windows(Pos(5, 1)).isEmpty)

    test("blocks and flatten"):
      val blocks = grid.blocks(2)
      assert(blocks.dimensions == Pos(2, 2))
      assert(blocks(Pos(0, 0)).asString == "ab\nef")
      assert(blocks(Pos(1, 1)).asString == "kl\nop")
      assert(blocks.flatten == grid)
      assertThrows[IllegalArgumentException](grid.blocks(3))

    test("padding"):
      assert(
        CharGrid.fromLines(Seq("ab", "cd")).pad('.', 1).asString ==
          "....\n.ab.\n.cd.\n...."
      )
      assert(grid.pad('.', 0) eq grid)
      assert(Grid.empty[Char].pad('.').isEmpty)
      assertThrows[IllegalArgumentException](grid.pad('.', -1))

    test("stacking"):
      val left = CharGrid.fromLines(Seq("ab", "cd"))
      val right = CharGrid.fromLines(Seq("12", "34"))
      val bottom = CharGrid.fromLines(Seq("ef", "gh"))

      assert(left.stackH(right).asString == "ab12\ncd34")
      assert(left.stackV(bottom).asString == "ab\ncd\nef\ngh")
      assert(Grid.empty[Char].stackH(left) == left)
      assert(left.stackV(Grid.empty) == left)
      assertThrows[IllegalArgumentException](left.stackH(CharGrid.fromLines(Seq("x"))))
      assertThrows[IllegalArgumentException](left.stackV(CharGrid.fromLines(Seq("xyz"))))

    test("corresponds"):
      val numbers = Grid.fromRows(Seq(Seq(1, 2), Seq(3, 4)))
      val strings = Grid.fromRows(Seq(Seq("1", "2"), Seq("3", "4")))
      assert(numbers.corresponds(strings)((number, string) => number.toString == string))
      assert(!numbers.corresponds(Grid.fromRows(Seq(Seq(1, 2))))(_ == _))

    test("flatten validation"):
      val unequal = Grid.fromRows(Seq(
        Seq(CharGrid.fromLines(Seq("a")), CharGrid.fromLines(Seq("bc")))
      ))
      assertThrows[IllegalArgumentException](unequal.flatten)

      val emptyInner = Grid.fromRows(Seq(Seq(Grid.empty[Char])))
      assertThrows[IllegalArgumentException](emptyInner.flatten)
