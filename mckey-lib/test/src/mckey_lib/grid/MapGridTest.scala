package mckey_lib.grid

import mckey_lib.geometry.grid.*
import utest.*

object MapGridTest extends TestSuite:
  private val baseMap = Map(Pos(0, 0) -> 'a', Pos(1, 0) -> 'b', Pos(0, 1) -> 'c')
  private val grid = MapGrid.fromMap(baseMap)

  val tests = Tests {
    test("bounds / accessors") {
      val bounds = grid.bounds.asInstanceOf[Box.NonEmpty]
      assert(bounds.bl == Pos(0, 0))
      assert(bounds.ur == Pos(1, 1))
      assert(grid.size == 3)
      assert(grid(Pos(1, 0)) == 'b')
      assert(grid.get(Pos(9, 9)).isEmpty)
      assert(grid.contains(Pos(0, 1)))
      assert(grid.get(Pos(0, 1)).contains('c'))
    }

    test("iterators") {
      assert(grid.values.toSet == Set('a', 'b', 'c'))
      assert(grid.count(_ != 'a') == 2)
      assert(grid.countA('a') == 1)
      assert(grid.allPos.toSet == Set(Pos(0, 0), Pos(1, 0), Pos(0, 1)))
      assert(grid.iterator.toMap == baseMap)
      assert(grid.posOf('c') == Some(Pos(0, 1)))
      assert(grid.allPosOf('a').toSet == Set(Pos(0, 0)))
    }

    test("updated / toGrid / render / mapWithPos") {
      val updated = grid.updated(Pos(1, 1), 'd')
      assert(updated.size == 4)
      assert(updated.get(Pos(1, 1)).contains('d'))

      val dense = grid.toGrid('.')
      assert(dense.mkString() == "ab\nc.")

      val rendered = grid.renderWithDefault(' ')(_.toString)
      assert(rendered == "ab\nc ")

      val mapped = grid.mapWithPos((_, c) => c.toUpper)
      assert(mapped.values.toSet == Set('A', 'B', 'C'))
    }

    test("rotations and flips") {
      assert(grid.rotCW.toGrid('.').mkString() == "ca\n.b")
      assert(grid.rotCCW.toGrid('.').mkString() == "b.\nac")
      assert(grid.flipX.toGrid('.').mkString() == "ba\n.c")
      assert(grid.flipY.toGrid('.').mkString() == "c.\nab")
    }

    test("rotations and flips preserve old bounding-box semantics for shifted sparse grids") {
      val shifted = MapGrid.fromMap(Map(Pos(-2, 4) -> 'A', Pos(0, 4) -> 'B', Pos(-1, 5) -> 'C'))

      assert(shifted.rotCW.renderWithDefault('.')(_.toString) == ".A\nC.\n.B")
      assert(shifted.rotCCW.renderWithDefault('.')(_.toString) == "B.\n.C\nA.")
      assert(shifted.flipX.renderWithDefault('.')(_.toString) == "B.A\n.C.")
      assert(shifted.flipY.renderWithDefault('.')(_.toString) == ".C.\nA.B")
    }

    test("around operations transform positions around explicit center or axis") {
      val single = MapGrid.single(Pos(2, 1), 'x')

      assert(single.rotCWAround(Pos.Zero).allPos.toSet == Set(Pos(-1, 2)))
      assert(single.rotCCWAround(Pos.Zero).allPos.toSet == Set(Pos(1, -2)))
      assert(single.flipXAround(0).allPos.toSet == Set(Pos(-2, 1)))
      assert(single.flipYAround(0).allPos.toSet == Set(Pos(2, -1)))
    }

    test("near — returns neighbors that exist in grid") {
      val ns = grid.near(Seq(Dir.N, Dir.E, Dir.S, Dir.W))()

      assert(ns(Pos(0, 0)).toSet == Set(Pos(1, 0), Pos(0, 1)))
    }

    test("mapWithPosToPos — transforms positions and values") {
      val shifted = grid.mapWithPosToPos((pos, c) => (pos + Pos(10, 10), c.toUpper))
      assert(shifted.allPos.toSet == Set(Pos(10, 10), Pos(11, 10), Pos(10, 11)))
      assert(shifted.values.toSet == Set('A', 'B', 'C'))
    }

    test("translate — shifts all positions") {
      val shifted = grid.translate(Pos(5, 5))
      assert(shifted.allPos.toSet == Set(Pos(5, 5), Pos(6, 5), Pos(5, 6)))
      assert(shifted.values.toSet == Set('a', 'b', 'c'))
    }

    test("merge — combines two grids") {
      val other = MapGrid.fromMap(Map(Pos(1, 1) -> 'd', Pos(0, 0) -> 'z'))
      val merged = grid.merge(other)
      assert(merged.size == 4)
      assert(merged(Pos(0, 0)) == 'z') // right-bias
      assert(merged(Pos(1, 1)) == 'd')
    }

    test("filter — removes elements by predicate") {
      val filtered = grid.filter(_ != 'b')
      assert(filtered.size == 2)
      assert(!filtered.contains(Pos(1, 0)))
    }

    test("fromGrid — converts dense to sparse") {
      val dense = Grid.fromRows(Seq(Seq('a', 'b'), Seq('c', '.')))
      val sparse = MapGrid.fromGrid(dense, _ == '.')
      assert(sparse.size == 3)
      assert(!sparse.contains(Pos(1, 1)))
    }

    test("parseChars — parses character grid") {
      val input = "a.b\n.c."
      val parsed = MapGrid.parseChars(input, '.')
      assert(parsed.size == 3)
      assert(parsed(Pos(0, 0)) == 'a')
      assert(parsed(Pos(2, 0)) == 'b')
      assert(parsed(Pos(1, 1)) == 'c')
      assert(MapGrid.fromString(input) == parsed)
    }

    test("Parse[MapGrid[Char]] drops background dots") {
      import mckey_lib.parser.Parse
      val parsed = summon[Parse[MapGrid[Char]]].parse("#.\n.#")
      assert(parsed.isRight)
      val grid = parsed.toOption.get
      assert(grid.size == 2)
      assert(grid(Pos(0, 0)) == '#')
      assert(grid(Pos(1, 1)) == '#')
      assert(!grid.contains(Pos(1, 0)))
    }

    test("mkString is safe for sparse grids with holes") {
      val sparse = MapGrid.fromMap(Map(Pos(0, 0) -> 1, Pos(2, 0) -> 2))

      assert(sparse.mkString() == "1 2")
      assert(sparse.renderWithMissing(_.toString, ".") == "1.2")
    }
  }
end MapGridTest
