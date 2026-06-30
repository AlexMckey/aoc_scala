package mckey_lib.grid.walker

import mckey_lib.geometry.grid.{Dir, Pos}
import utest.*

object WalkerTest extends TestSuite:

  val tests = Tests:

    test("moves forward, backward, and by instruction pair"):
      val start = Walker.at(Pos(2, 2), Dir.E)

      assert(start.step == Walker(Pos(3, 2), Dir.E))
      assert(start.stepBack == Walker(Pos(1, 2), Dir.E))
      assert(start.forward(3) == Walker(Pos(5, 2), Dir.E))
      assert(start.backward(2) == Walker(Pos(0, 2), Dir.E))
      assert(start.move(Dir.N -> 2) == Walker(Pos(2, 0), Dir.E))
      assert(start.move(Dir.N, 0) eq start)

    test("turns in place"):
      val start = Walker.at(Pos(2, 2), Dir.N)

      assert(start.turnRight == Walker(Pos(2, 2), Dir.E))
      assert(start.turnLeft == Walker(Pos(2, 2), Dir.W))
      assert(start.turnAround == Walker(Pos(2, 2), Dir.S))

    test("validates movement"):
      val start = Walker.at(Pos.Zero, Dir.N)

      assertThrows[IllegalArgumentException](start.forward(-1))
      assertThrows[IllegalArgumentException](start.walk(-1).toVector)
      assertThrows[IllegalArgumentException](Walker.at(Pos.Zero, Dir.Stand).step)
      assertThrows[IllegalArgumentException](start.move(Dir.Stand))
      assert(start.move(Dir.Stand, 0) eq start)
      assert(Walker.at(Pos.Zero, Dir.Stand).walk(0).isEmpty)

    test("walks from the next state"):
      val start = Walker.at(Pos.Zero, Dir.E)

      assert(start.walk(3).toVector == Vector(
        Walker(Pos(1, 0), Dir.E),
        Walker(Pos(2, 0), Dir.E),
        Walker(Pos(3, 0), Dir.E)
      ))

    test("walkWhile stops before the first rejected state"):
      val start = Walker.at(Pos.Zero, Dir.E)

      assert(start.walkWhile(_.pos.x < 3).toVector == Vector(
        Walker(Pos(1, 0), Dir.E),
        Walker(Pos(2, 0), Dir.E)
      ))

    test("walkUntil returns the accepted path and stop state"):
      val start = Walker.at(Pos.Zero, Dir.E)

      val (path, stop) = start.walkUntil(_.pos.x < 3)
      assert(path == Vector(
        Walker(Pos(1, 0), Dir.E),
        Walker(Pos(2, 0), Dir.E)
      ))
      assert(stop == Walker(Pos(3, 0), Dir.E))
