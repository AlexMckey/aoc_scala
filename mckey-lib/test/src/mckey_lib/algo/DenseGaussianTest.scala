package mckey_lib.algo

import utest.*

object DenseGaussianTest extends TestSuite:
  val tests = Tests {
    test("solves a unique system") {
      val solution = DenseGaussian.solve(
        Seq(Seq(1, 1), Seq(2, 3)),
        Seq(3, 8),
      ).get

      assert(solution.particular.contains(Vector(1, 2)))
      assert(solution.fixed(0).contains(1))
      assert(solution.fixed(1).contains(2))
      assert(solution.free.isEmpty)
    }

    test("returns None for an inconsistent system") {
      assert(DenseGaussian.solve(Seq(Seq(1, 0), Seq(1, 0)), Seq(1, 2)).isEmpty)
      assert(DenseGaussian.solve(Seq(Seq(0, 0)), Seq(5)).isEmpty)
    }

    test("parametrizes one free variable") {
      val solution = DenseGaussian.solve(Seq(Seq(1, 1)), Seq(5)).get

      assert(solution.dependent == Seq(0))
      assert(solution.free == Seq(1))
      assert(solution.fixed(0).isEmpty)
      assert(solution.particular.contains(Vector(5, 0)))
      assert(solution.evaluate(Seq(2)).contains(Vector(3, 2)))
    }

    test("reports a fixed variable beside free ones") {
      val solution = DenseGaussian.solve(
        Seq(Seq(1, 0, 0), Seq(0, 1, 1)),
        Seq(3, 10),
      ).get

      assert(solution.fixed(0).contains(3))
      assert(solution.fixed(1).isEmpty)
      assert(solution.fixed(2).isEmpty)
      assert(solution.evaluate(Seq(4)).contains(Vector(3, 6, 4)))
    }

    test("accepts only the free values that make every variable integral") {
      val solution = DenseGaussian.solve(Seq(Seq(2, 1)), Seq(1)).get

      assert(solution.particular.isEmpty)
      assert(solution.evaluate(Seq(1)).contains(Vector(0, 1)))
      assert(solution.evaluate(Seq(0)).isEmpty)
    }

    test("divides an integral pivot") {
      val solution = DenseGaussian.solve(Seq(Seq(2)), Seq(4)).get

      assert(solution.fixed(0).contains(2))
      assert(DenseGaussian.solve(Seq(Seq(2)), Seq(1)).get.fixed(0).isEmpty)
    }

    test("solves a system that needs back substitution") {
      val solution = DenseGaussian.solve(
        Seq(Seq(1, 1, 1), Seq(0, 2, 1), Seq(0, 0, 1)),
        Seq(6, 5, 3),
      ).get

      assert(solution.particular.contains(Vector(2, 1, 3)))
    }

    test("swaps in a pivot from a lower row") {
      val solution = DenseGaussian.solve(
        Seq(Seq(0, 1), Seq(1, 0)),
        Seq(4, 7),
      ).get

      assert(solution.particular.contains(Vector(7, 4)))
    }

    test("keeps a redundant consistent equation") {
      val solution = DenseGaussian.solve(
        Seq(Seq(1, 1), Seq(2, 2)),
        Seq(5, 10),
      ).get

      assert(solution.evaluate(Seq(1)).contains(Vector(4, 1)))
    }

    test("solves an empty system") {
      val solution = DenseGaussian.solve(Seq.empty[Seq[Int]], Seq.empty[Int]).get

      assert(solution.variables == 0)
      assert(solution.particular.contains(Vector.empty))
    }
  }
