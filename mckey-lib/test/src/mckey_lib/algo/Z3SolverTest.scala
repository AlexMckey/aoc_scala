package mckey_lib.algo

import utest.*

object Z3SolverTest extends TestSuite:
  import Z3Solver.*

  val tests = Tests {
    test("returns the unique integers") {
      val values = Z3Solver.reals:
        val x = real("x")
        val y = real("y")
        x === int(1)
        y === x + int(2)
        uniqueInts(Seq(x, y))

      assert(values.contains(Seq(1, 3)))
    }

    test("returns None for a contradiction") {
      val value = Z3Solver.reals:
        val x = real("x")
        x === int(1)
        x === int(2)
        uniqueInt(x)

      assert(value.isEmpty)
    }

    test("returns None when the variable is free") {
      val value = Z3Solver.reals:
        val x = real("x")
        val y = real("y")
        x + y === int(5)
        uniqueInt(x)

      assert(value.isEmpty)
    }

    test("accepts an integer answer beside a fractional variable") {
      val values = Z3Solver.reals:
        val m = real("m")
        val x = real("x")
        m * 2 === int(3)
        x === m * 2
        (uniqueInt(m), uniqueInt(x))

      assert(values == (None, Some(3)))
    }
  }
