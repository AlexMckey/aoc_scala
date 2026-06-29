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
      catch case _: java.lang.AssertionError => true

      assert(thrown)
    }

    test("binarySearch — проверяет инвариант end=true") {
      val thrown = try
        BinarySearch.binarySearch(0, 10)(identity)(_ > 10)
        false
      catch case _: java.lang.AssertionError => true

      assert(thrown)
    }
  }
end BinarySearchTest
