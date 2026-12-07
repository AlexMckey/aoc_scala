package mckey_lib.algo

import mckey_lib.rational.*
import utest.*

object SparseGaussianTest extends TestSuite:
  import SparseGaussian.Equation

  val tests = Tests {
    test("solves a unique system") {
      val solved = SparseGaussian.solve(Seq(
        Equation(3)("x" -> 1, "y" -> 1),
        Equation(8)("x" -> 2, "y" -> 3),
      )).get

      assert(solved.fixed("x").contains(Rational(1)))
      assert(solved.fixed("y").contains(Rational(2)))
      assert(solved.free.isEmpty)
    }

    test("returns None for an inconsistent system") {
      assert(SparseGaussian.solve(Seq(Equation(1)("x" -> 1), Equation(2)("x" -> 1))).isEmpty)
      assert(SparseGaussian.solve(Seq(Equation(5)())).isEmpty)
      assert(SparseGaussian.solve(Seq(
        Equation(1)("y" -> 1, "x" -> -1),
        Equation(2)("y" -> 1, "x" -> -1),
      )).isEmpty)
    }

    test("omits a variable that is not unique") {
      val solved = SparseGaussian.solve(Seq(Equation(5)("x" -> 1, "y" -> 1))).get

      assert(solved.fixed("x").isEmpty)
      assert(solved.fixed("y").isEmpty)
      assert(solved.dependent == Seq("x"))
      assert(solved.free == Seq("y"))
    }

    test("returns a fixed variable beside free ones") {
      val solved = SparseGaussian.solve(Seq(
        Equation(3)("x" -> 1),
        Equation(10)("y" -> 1, "z" -> 1),
      )).get

      assert(solved.fixed("x").contains(Rational(3)))
      assert(solved.fixed("y").isEmpty)
      assert(solved.fixed("z").isEmpty)
      assert(solved.free == Seq("z"))
    }

    test("returns a fractional value") {
      val solved = SparseGaussian.solve(Seq(Equation(1)("x" -> 2))).get

      assert(solved.fixed("x").contains(1L \ 2))
    }

    test("keeps an integer answer when another variable is fractional") {
      val solved = SparseGaussian.solve(Seq(
        Equation(1)("a" -> 1),
        Equation(2)("b" -> 1),
        Equation(0)("m" -> 2, "a" -> -1, "b" -> -1),
        Equation(0)("x" -> 1, "m" -> -2),
      )).get

      assert(solved.fixed("m").contains(3L \ 2))
      assert(solved.fixed("x").contains(Rational(3)))
    }

    test("keeps a redundant consistent equation") {
      val solved = SparseGaussian.solve(Seq(Equation(4)("x" -> 1), Equation(8)("x" -> 2))).get

      assert(solved.fixed("x").contains(Rational(4)))
    }

    test("omits an unknown variable and accepts an empty system") {
      val solved = SparseGaussian.solve(Seq(Equation(4)("x" -> 1))).get

      assert(solved.fixed("missing").isEmpty)
      assert(SparseGaussian.solve(Seq.empty[Equation[String]]).get.rank == 0)
    }

    test("drops zero coefficients when scaling") {
      val scaled = Equation(4)("x" -> 2, "y" -> -2) * Rational(0)

      assert(scaled.coefficients.isEmpty)
      assert(scaled.constant == Rational(0))
    }
  }
