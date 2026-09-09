package mckey_lib

import utest.*

object ImportBundlesTest extends TestSuite:
  val tests = Tests:
    test("aoc bundle exports solution and parser helpers"):
      import mckey_lib.aoc.*
      import mckey_lib.syntax.toRight

      val parsed = summon[Parse[Int]].parse("42")
      val result: EResult = 42.toRight
      val typed = summon[Parse[Int]].sepBy(Sep.Hws).parse("1  2")

      assert(parsed == Right(42))
      assert(result == Right(42))
      assert(typed == Right(List(1, 2)))

    test("grids bundle exports grid, geometry, givens, and grid extensions"):
      import mckey_lib.grids.*
      import mckey_lib.grids.given

      val grid = CharGrid.fromLines(Vector("ab", "cd"))
      val moved = Pos.Zero + Dir.E

      assert(grid(Pos(1, 1)) == 'd')
      assert(summon[Ordering[Pos]].compare(Pos(0, 0), Pos(1, 0)) < 0)
      assert(moved == Pos(1, 0))
      assert(grid.blocks(1).flatten == grid)

    test("algo bundle exports graph and traversal helpers"):
      import mckey_lib.algo.*

      val next: Neighbors[Int] = n => if n < 3 then List(n + 1) else Nil
      val graph = Graph.fromEdges(List(Edge(1, 2), Edge(2, 3)))

      assert(BFS(1, next).distanceTo(3).contains(2))
      assert(graph.hasEdge(1, 2))
      assert(graph.bfs(1).distanceTo(3).contains(2))
      // PriorityQueue is part of the advanced search stack
      assert(PriorityQueue != null)

    test("syntax bundle exports ops and collection helpers"):
      import mckey_lib.syntax.*

      assert(List(1, 2, 3).sumMap(identity) == 6)
      assert(List(1, 2, 3).middle == 2)
      val parsedLong = "123" match
        case L(value) => value
      assert(parsedLong == 123L)
      assert(1.pipe(_ + 1) == 2)
