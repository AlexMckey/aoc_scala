package mckey_lib.search

import mckey_lib.search.BinarySearch
import utest.*

object BinarySearchTest extends TestSuite:
  val tests = Tests {
    test("binarySearch — находит первый Int, где predicate становится true") {
      val result = BinarySearch.binarySearch(0, 20)(n => n * n)(_ >= 100)

      assert(result == (10 -> 100))
    }

    test("binarySearch — работает с Long") {
      val result = BinarySearch.binarySearch(0L, 100L)(identity)(_ >= 37L)

      assert(result == (37L -> 37L))
    }

    test("binarySearch — проверяет инвариант start=false") {
      val thrown = try
        BinarySearch.binarySearch(0, 10)(identity)(_ >= 0)
        false
      catch case _: IllegalArgumentException => true

      assert(thrown)
    }

    test("binarySearch — проверяет инвариант end=true") {
      val thrown = try
        BinarySearch.binarySearch(0, 10)(identity)(_ > 10)
        false
      catch case _: IllegalArgumentException => true

      assert(thrown)
    }

    test("binarySearchFirstTrue is an alias of binarySearch") {
      assert(
        BinarySearch.binarySearchFirstTrue(0, 20)(n => n * n)(_ >= 100) ==
          BinarySearch.binarySearch(0, 20)(n => n * n)(_ >= 100)
      )
    }

    test("binarySearchLastFalse returns the last false index") {
      // first true for n*n >= 100 is 10; last false is 9
      assert(BinarySearch.binarySearchLastFalse(0, 20)(n => n * n)(_ >= 100) == (9 -> 81))
    }

    test("expandBound finds an upper bound by exponential growth") {
      val (hi, value) = BinarySearch.expandBound(0)(identity)(_ >= 100)
      assert(hi >= 100)
      assert(value == hi)
    }

    test("binarySearchUnbounded finds first true without a known end") {
      assert(BinarySearch.binarySearchUnbounded(0)(n => n * n)(_ >= 100) == (10 -> 100))
    }
  }
end BinarySearchTest
