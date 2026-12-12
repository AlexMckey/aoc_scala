package mckey_lib.geometry.grid

import mckey_lib.Pair
import mckey_lib.parser.Parse
import utest.*

object PosTest extends TestSuite:
  private val Epsilon = 1e-9
  private val Center = Pos(2, 3)

  private def approximately(actual: Double, expected: Double): Boolean =
    (actual - expected).abs < Epsilon

  val tests = Tests {
    // ======================================================================
    // Basic Pos values and arithmetic
    // ======================================================================
    test("Pos.toString / pair return a compact representation") {
      val pos = Pos(3, -4)

      assert(pos.toString == "(3,-4)")
      assert(pos.pair == (3, -4))
    }

    test("Pos.Zero / Start / Origin refer to (0,0)") {
      assert(Pos.Zero == Pos(0, 0))
      assert(Pos.Start == Pos.Zero)
      assert(Pos.Origin == Pos.Zero)
    }

    test("magnitude / abs / sign compute Manhattan magnitude, absolute values, and signs") {
      val pos = Pos(-3, 4)

      assert(pos.magnitude == 7)
      assert(pos.abs == Pos(3, 4))
      assert(pos.sign == Pos(-1, 1))
      assert(Pos(Int.MinValue, 1).magnitude == 2147483649L)
    }

    test("unary_- / flip negate coordinates") {
      val pos = Pos(3, -4)

      assert(-pos == Pos(-3, 4))
      assert(pos.flip == Pos(-3, 4))
    }

    test("*, /, +, -, % perform component-wise arithmetic") {
      val left = Pos(8, 9)
      val right = Pos(3, 4)

      assert(left * 2 == Pos(16, 18))
      assert(left / 2 == Pos(4, 4))
      assert(left + right == Pos(11, 13))
      assert(left - right == Pos(5, 5))
      assert(left %% right == Pos(2, 1))
    }

    test("min / max select component-wise extrema") {
      val left = Pos(5, -2)
      val right = Pos(3, 10)

      assert((left min right) == Pos(3, -2))
      assert((left max right) == Pos(5, 10))
    }

    test(">=< checks containment in a zero-based half-open rectangle") {
      val bounds = Pos(4, 5)

      assert(Pos(0, 0) >=< bounds)
      assert(Pos(3, 4) >=< bounds)
      assert(!(Pos(4, 4) >=< bounds))
      assert(!(Pos(-1, 2) >=< bounds))
    }

    test(">=< Box checks containment in an inclusive Box") {
      val box = Box(Pos(-2, -1), Pos(3, 4))

      assert(Pos(-2, -1) >=< box)
      assert(Pos(3, 4) >=< box)
      assert(Pos(0, 0) >=< box)
      assert(!(Pos(4, 0) >=< box))
    }

    // ======================================================================
    // Pos geometry
    // ======================================================================
    test("|-| / manhattanDistance compute Manhattan distance") {
      val from = Pos(-1, 2)
      val to = Pos(4, -2)

      assert((from |-| to) == 9)
      assert(from.manhattanDistance(to) == 9)
      assert(to.manhattanDistance() == 6)
    }

    test("product / dot / cross compute coordinate, dot, and cross products") {
      val left = Pos(3, 4)
      val right = Pos(5, -2)

      assert(left.product == 12L)
      assert((left dot right) == 7L)
      assert((left cross right) == -26L)
    }

    test("shoelace and Pick preserve integer-area preconditions") {
      val square = Vector(Pos(0, 0), Pos(4, 0), Pos(4, 3), Pos(0, 3))
      val halfUnitTriangle = Vector(Pos(0, 0), Pos(1, 0), Pos(0, 1))

      assert(Pos.shoelace(square) == 12L)
      assert(Pos.shoelace2(square) == 24L)
      assert(Pos.picks(interior = 6L, boundary = 8L) == 9L)
      assert(Pos.picks2(interior = 6L, boundary = 8L) == 18L)
      assert(Pos.shoelace2(halfUnitTriangle) == 1L)
      assert(Pos.picks2(interior = 0L, boundary = 3L) == 1L)
      assertThrows[IllegalArgumentException](Pos.shoelace(halfUnitTriangle))
      assertThrows[IllegalArgumentException](Pos.picks(interior = 0L, boundary = 3L))
    }

    test("angle / distance compute angle and Euclidean distance to a point") {
      val pos = Pos(0, 0)

      assert(approximately(pos.distanceTo(Pos(3, 4)), 5.0))
      assert(approximately(pos.angle(Pos(1, 0)), 0.0))
      assert(approximately(pos.angle(Pos(0, 1)), 90.0))
    }

    test("swap / rotations transform coordinates") {
      val pos = Pos(2, 5)

      assert(pos.swap == Pos(5, 2))
      assert(pos.rotL == Pos(5, -2))
      assert(pos.ccw == Pos(5, -2))
      assert(pos.rotR == Pos(-5, 2))
      assert(pos.cw == Pos(-5, 2))
      assert(pos.rotLMath == Pos(-5, 2))
      assert(pos.rotRMath == Pos(5, -2))
      assert(pos.rotL(2) == Pos(-2, -5))
      assert(pos.rotR(3) == Pos(5, -2))
    }

    // ======================================================================
    // Dir integration
    // ======================================================================
    test("Dir.apply / Pos.asDir normalize a vector to a direction") {
      assert(Dir(Pos(10, -4)) == Dir.NE)
      assert(Pos(-2, 7).asDir == Dir.SW)
      assert(Pos.Zero.asDir == Dir.Stand)
    }

    test("Pos + Dir / toDir / ~ move a position in a direction") {
      val pos = Pos(5, 5)

      assert(pos + Dir.N == Pos(5, 4))
      assert(pos.toDir(Dir.E) == Pos(6, 5))
      assert(pos.toDir(Dir.SW, 3) == Pos(2, 8))
      assert((pos ~ Dir.W) == Pos(4, 5))
    }

    test("goDir / ~~ create an infinite ray in a direction") {
      val pos = Pos(1, 1)

      assert(pos.goDir(Dir.E).take(4).toList == List(Pos(1, 1), Pos(2, 1), Pos(3, 1), Pos(4, 1)))
      assert((pos ~~ Dir.S).take(3).toList == List(Pos(1, 1), Pos(1, 2), Pos(1, 3)))
    }

    test("walk / walkFrom enumerate step routes with and without the start position") {
      val moves = List(Dir.E -> 2, Dir.S -> 1, Dir.W -> 0, Dir.N -> 1)

      assert(Pos.walk(Pos.Zero, Dir.E, 3).toList == List(Pos(1, 0), Pos(2, 0), Pos(3, 0)))
      assert(Pos.walkFrom(Pos.Zero, Dir.E, 3).toList == List(Pos(0, 0), Pos(1, 0), Pos(2, 0), Pos(3, 0)))
      assert(Pos.walk(Pos.Zero, moves).toList == List(Pos(1, 0), Pos(2, 0), Pos(2, 1), Pos(2, 0)))
      assert(Pos.walkFrom(Pos.Zero, moves).toList == Pos.Zero :: Pos.walk(Pos.Zero, moves).toList)
      assertThrows[IllegalArgumentException](Pos.walk(Pos.Zero, Dir.N, -1).toList)
    }

    test("manhattanMovesTo / +-> split a diagonal direction into axis steps") {
      val from = Pos(1, 1)
      val to = Pos(4, -3)
      val expected = Vector(Dir.N, Dir.E)

      assert(from.manhattanMovesTo(to) == expected)
      assert((from +-> to) == expected)
    }

    test("toPos enumerates positions through the destination") {
      val points = (Pos(0, 0) toPos Pos(3, 3)).toList

      assert(points == List(Pos(0, 0), Pos(1, 1), Pos(2, 2), Pos(3, 3)))
    }

    test("toPos returns one position for identical endpoints") {
      val points = (Center toPos Center).toList

      assert(points == List(Center))
    }

    test("untilPos enumerates positions excluding the destination") {
      val points = (Pos(0, 0) untilPos Pos(3, 0)).toList

      assert(points == List(Pos(0, 0), Pos(1, 0), Pos(2, 0)))
    }

    test("untilPos returns an empty iterator for identical endpoints") {
      assert((Center untilPos Center).isEmpty)
    }

    // ======================================================================
    // Neighbors and sets
    // ======================================================================
    test("nearAxis / nearDiag / nearAll return neighbors in the expected order") {
      val pos = Pos(2, 2)

      assert(pos.nearAxis == Vector(Pos(2, 1), Pos(3, 2), Pos(2, 3), Pos(1, 2)))
      assert(pos.nearDiag == Vector(Pos(3, 1), Pos(3, 3), Pos(1, 3), Pos(1, 1)))
      assert(pos.nearAll == Vector(Pos(2, 1), Pos(3, 1), Pos(3, 2), Pos(3, 3), Pos(2, 3), Pos(1, 3), Pos(1, 2), Pos(1, 1)))
    }

    test("allArea returns the position and all neighbors") {
      val pos = Pos(2, 2)

      assert(pos.allArea == pos +: pos.nearAll)
      assert(pos.allArea.size == 9)
    }

    test("in / notIn check Set membership") {
      val points = Set(Pos(1, 1), Pos(2, 2))

      assert(Pos(1, 1).in(points))
      assert(Pos(3, 3).notIn(points))
      assert(!Pos(2, 2).notIn(points))
    }

    // ======================================================================
    // Pos companion / parser / ordering
    // ======================================================================
    test("Pos.unapply parses supported formats") {
      assert(Pos.unapply("(1,2)") == Some(Pos(1, 2)))
      assert(Pos.unapply(" ( -3 ; 4 ) ") == Some(Pos(-3, 4)))
      assert(Pos.unapply("-3,4") == Some(Pos(-3, 4)))
      assert(Pos.unapply("5;-6") == Some(Pos(5, -6)))
      assert(Pos.unapply("3 4") == Some(Pos(3, 4)))
    }

    test("Parse[Pos] accepts supported formats") {
      val parser = summon[Parse[Pos]]

      assert(parser.parse("(7,8)") == Right(Pos(7, 8)))
      assert(parser.parse("7;8") == Right(Pos(7, 8)))
      assert(parser.parse("7 8") == Right(Pos(7, 8)))
      assert(parser.parse("bad").isLeft)
    }

    test("Pos.near builds filtered Neighbors") {
      val neighbors = Pos.near(Vector(Dir.N, Dir.E, Dir.S, Dir.W))((_, next) => next >=< Pos(3, 3))

      assert(neighbors(Pos(0, 0)) == Vector(Pos(1, 0), Pos(0, 1)))
    }

    test("Pos.boundingBox builds a Box around positions") {
      val box = Pos.boundingBox(List(Pos(3, -1), Pos(-2, 4), Pos(1, 2))) match
        case b: Box.NonEmpty => b
        case _ => throw new Exception()

      assert(box.bl == Pos(-2, -1))
      assert(box.br == Pos(3, -1))
      assert(box.ur == Pos(3, 4))
      assert(box.ul == Pos(-2, 4))
      assert(box.corners == List(box.bl, box.br, box.ur, box.ul))
      assert(Pos.boundingBox(Nil) == Box.Empty)
      assert(Pos.boundingBox(Iterator(Pos(3, -1), Pos(-2, 4), Pos(1, 2))) == box)
    }

    test("Box combines, intersects, expands, and enumerates inclusive bounds") {
      val box = Box(Pos(-2, -1), Pos(3, 4))
      val overlap = Box(Pos(1, 2), Pos(6, 8))

      assert(box.intersect(overlap) == Box(Pos(1, 2), Pos(3, 4)))
      assert(box.intersect(Box(Pos(4, 0), Pos(5, 1))) == Box.Empty)
      assert(box.intersect(Box.Empty) == Box.Empty)
      assert(box.union(overlap) == Box(Pos(-2, -1), Pos(6, 8)))
      assert(Box.Empty.union(box) == box)
      assert(box.expandToInclude(Pos(6, -3)) == Box(Pos(-2, -3), Pos(6, 4)))

      val unit = Box(Pos(1, 2), Pos(2, 3)).toOption.get
      assert(unit.dimensions == (2, 2))
      assert(unit.area == 4L)
      assert(unit.iterator.toSet == Set(Pos(1, 2), Pos(2, 2), Pos(1, 3), Pos(2, 3)))
    }

    test("Box inflate and deflate require non-negative amounts") {
      val box = Box(Pos(1, 1), Pos(3, 3))

      assert(box.inflate(1) == Box(Pos(0, 0), Pos(4, 4)))
      assert(box.deflate(1) == Box(Pos(2, 2), Pos(2, 2)))
      assert(box.deflate(2) == Box.Empty)
      assertThrows[IllegalArgumentException](box.inflate(-1))
      assertThrows[IllegalArgumentException](box.deflate(-1))
      assertThrows[IllegalArgumentException](box.deflate(Int.MinValue))
    }

    test("Pos.latticeLine uses the greatest-common-divisor step") {
      val points = Pos.latticeLine(Pos(0, 0), Pos(6, 4)).toList

      assert(points == List(Pos(0, 0), Pos(3, 2), Pos(6, 4)))
      assert(Pos.latticeLine(Pos(2, 2), Pos(2, 2)).toList == List(Pos(2, 2)))
      assert(Pos.latticeLine(Pos(6, 4), Pos(0, 0)).toList == List(Pos(6, 4), Pos(3, 2), Pos(0, 0)))
      assert(Pos.latticeLine(Pos(3, 0), Pos(0, 0)).toList == List(Pos(3, 0), Pos(2, 0), Pos(1, 0), Pos(0, 0)))
    }

    test("Pos.bresenhamLine builds a rasterized discrete line") {
      val points = Pos.bresenhamLine(Pos(0, 0), Pos(6, 4)).toList

      assert(points == List(Pos(0, 0), Pos(1, 1), Pos(2, 1), Pos(3, 2), Pos(4, 3), Pos(5, 3), Pos(6, 4)))
      assert(Pos.bresenhamLine(Pos(2, 2), Pos(2, 2)).toList == List(Pos(2, 2)))
    }

    test("Pair[Int].asPos converts a pair to Pos") {
      val pair: Pair[Int] = (9, -4)

      assert(pair.asPos == Pos(9, -4))
    }

    test("posOrdering sorts by y and then x") {
      val points = List(Pos(2, 1), Pos(1, 0), Pos(0, 1), Pos(3, 0))

      assert(points.sorted == List(Pos(1, 0), Pos(3, 0), Pos(0, 1), Pos(2, 1)))
    }

    // ======================================================================
    // Dir / Dirs
    // ======================================================================
    test("Dir constants / values contain stand, axis, and diagonal directions") {
      assert(Dir.values == Vector(Dir.Stand, Dir.N, Dir.NE, Dir.E, Dir.SE, Dir.S, Dir.SW, Dir.W, Dir.NW))
      assert(Dirs.Axis == Vector(Dir.N, Dir.E, Dir.S, Dir.W))
      assert(Dirs.Diag == Vector(Dir.NE, Dir.SE, Dir.SW, Dir.NW))
      assert(Dirs.All == Dirs.Axis ++ Dirs.Diag)
    }

    test("Dir.between / fromChar / unapply create directions from different inputs") {
      assert(Dir.between(Pos(0, 0), Pos(10, -5)) == Dir.NE)
      assert(Dir.fromChar('^') == Dir.N)
      assert(Dir.fromChar('D') == Dir.S)
      assert(Dir.fromChar('>') == Dir.E)
      assert(Dir.fromChar('<') == Dir.W)
      assert(Dir.fromCharOption('?').isEmpty)
      assertThrows[IllegalArgumentException](Dir.fromChar('?'))
      assert(Dir.unapply("North") == Some(Dir.N))
      assert(Dir.unapply("?").isEmpty)
    }

    test("Dir rotations rotate directions") {
      assert(Dir.N.rotR == Dir.E)
      assert(Dir.N.rotL == Dir.W)
      assert(Dir.E.flip == Dir.W)
      assert(Dir.N.rotR(2) == Dir.S)
      assert(Dir.N.rotL(3) == Dir.E)
      assert(Dir.N.rotR45 == Dir.NE)
      assert(Dir.N.rotL45 == Dir.NW)
    }

    test("rotR45 completes a full turn") {
      assert(Dir.N.rotR45 == Dir.NE)
      assert(Dir.NE.rotR45 == Dir.E)
      assert(Dir.E.rotR45 == Dir.SE)
      assert(Dir.SE.rotR45 == Dir.S)
      assert(Dir.S.rotR45 == Dir.SW)
      assert(Dir.SW.rotR45 == Dir.W)
      assert(Dir.W.rotR45 == Dir.NW)
      assert(Dir.NW.rotR45 == Dir.N)
    }

    test("Dir.simplify splits a diagonal into two axis directions") {
      assert(Dir.NE.simplify == Vector(Dir.N, Dir.E))
      assert(Dir.SW.simplify == Vector(Dir.S, Dir.W))
      assert(Dir.N.simplify == Vector(Dir.N))
    }

    test("Dir predicates distinguish stand, axis, and diagonal directions") {
      assert(Dir.Stand.isStand)
      assert(!Dir.N.isStand)
      assert(Dir.N.isAxis)
      assert(!Dir.N.isDiag)
      assert(Dir.NE.isDiag)
      assert(!Dir.NE.isAxis)
    }

    test("Dir.name returns the canonical direction name") {
      assert(Dir.values.map(_.name) == Vector("Stand", "N", "NE", "E", "SE", "S", "SW", "W", "NW"))
      assert(Dir.fromChar('^').name == "N")
      assert(Dir.fromChar('U').name == "N")
      assert(Dir.fromChar('v').name == "S")
    }

    test("dirOrdering sorts directions in Dir.values order") {
      import Dir.given

      val dirs = List(Dir.W, Dir.N, Dir.Stand, Dir.SE)

      assert(dirs.sorted == List(Dir.Stand, Dir.N, Dir.SE, Dir.W))
    }
  }
end PosTest
