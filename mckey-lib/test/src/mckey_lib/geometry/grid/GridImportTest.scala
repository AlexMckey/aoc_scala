package mckey_lib.geometry.grid_import_test

import mckey_lib.geometry.grid.{Dir, Pos}
import mckey_lib.parser.Parse
import utest.*

object GridImportTest extends TestSuite:
  val tests = Tests {
    test("Pos and Dir operations work with selective imports") {
      assert(Pos(1, 2) + Dir.E == Pos(2, 2))
      assert(Pos(1, 2).toDir(Dir.N) == Pos(1, 1))
      assert(Pos(1, 2) - Dir.S == Pos(1, 1))
    }

    test("Parse[Dir] is available from the Dir companion") {
      val parser = summon[Parse[Dir]]

      assert(parser.parse("R") == Right(Dir.E))
      assert(parser.parse("^") == Right(Dir.N))
      assert(parser.parse("bad").isLeft)
    }
  }
end GridImportTest
