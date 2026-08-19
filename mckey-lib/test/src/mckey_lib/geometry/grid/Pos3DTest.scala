package mckey_lib.geometry.grid

import mckey_lib.parser.Parse
import utest.*

object Pos3DTest extends TestSuite:
  val tests = Tests:
    test("Pos3D arithmetic and distances"):
      val left = Pos3D(3, -4, 5)
      val right = Pos3D(-2, 6, 1)

      assert(left.tuple == (3, -4, 5))
      assert(left.magnitude == 12L)
      assert(Pos3D(Int.MinValue, 0, 0).magnitude == 2147483648L)
      assert(-left == Pos3D(-3, 4, -5))
      assert(left * 2 == Pos3D(6, -8, 10))
      assert(left / 2 == Pos3D(1, -2, 2))
      assert(left + right == Pos3D(1, 2, 6))
      assert(left - right == Pos3D(5, -10, 4))
      assert((left |-| right) == 19L)
      assert((Pos3D.Zero <-> Pos3D(2, 3, 6)) == 49L)

    test("Pos3D products"):
      val left = Pos3D(1, 2, 3)
      val right = Pos3D(4, 5, 6)

      assert(left.product == 6L)
      assert((left dot right) == 32L)
      assert((left cross right) == Pos3D(-3, 6, -3))

    test("Parse[Pos3D] accepts supported formats"):
      val parser = summon[Parse[Pos3D]]

      assert(Pos3D.unapply("(1, -2, 3)") == Some(Pos3D(1, -2, 3)))
      assert(Pos3D.unapply("1;2;3") == Some(Pos3D(1, 2, 3)))
      assert(Pos3D.unapply("bad").isEmpty)
      assert(Pos3D.unapply("999999999999,0,0").isEmpty)
      assert(parser.parse("1,2,3") == Right(Pos3D(1, 2, 3)))
      assert(parser.parse("bad").isLeft)

    test("Pos3D rotations contain 24 unique orientations"):
      val rotations = Pos3D(1, 2, 3).rotations

      assert(rotations.size == 24)
      assert(rotations.distinct.size == 24)
      assert(rotations.contains(Pos3D(1, 2, 3)))

    test("Dir3D normalization and groups"):
      assert(Dir3D(Pos3D(8, -3, 0)) == Dir3D(Pos3D(1, -1, 0)))
      assert(Dir3D.between(Pos3D.Zero, Pos3D(0, 0, 9)) == Dir3D.B)
      assert(Dir3D.values.size == 27)
      assert(Dirs3D.Axis.size == 6)
      assert(Dirs3D.Diag.size == 20)
      assert(Dirs3D.All.distinct.size == 26)
      assert(!Dirs3D.All.contains(Dir3D.Stand))

    test("Dir3D predicates, flip, and simplify"):
      val diagonal = Dir3D(Pos3D(1, -1, 1))

      assert(Dir3D.Stand.isStand)
      assert(Dir3D.N.isAxis)
      assert(!Dir3D.N.isDiag)
      assert(diagonal.isDiag)
      assert(diagonal.flip == Dir3D(Pos3D(-1, 1, -1)))
      assert(diagonal.simplify == Vector(Dir3D.E, Dir3D.N, Dir3D.B))

    test("Pos3D direction movement and neighbors"):
      val pos = Pos3D(10, 20, 30)

      assert(pos + Dir3D.N == Pos3D(10, 19, 30))
      assert(pos.toDir(Dir3D.F, 3) == Pos3D(10, 20, 27))
      assert(pos.nearAxis.size == 6)
      assert(pos.nearAll.size == 26)
      assert(pos.nearAll.distinct.size == 26)
