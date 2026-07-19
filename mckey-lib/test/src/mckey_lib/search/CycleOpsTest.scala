package mckey_lib.search

import mckey_lib.search.CycleOps
import utest.*

object CycleOpsTest extends TestSuite:
  val tests = Tests {
    test("detectCycle — находит повторяющийся цикл") {
      val iterator = Iterator.continually(List(1, 2, 3)).flatten

      assert(CycleOps.detectCycle(iterator, numReps = 2) == Some(0 -> 3))
    }

    test("detectCycle — учитывает predicate начала цикла") {
      val iterator = Iterator.continually(List(1, 2, 3)).flatten

      assert(CycleOps.detectCycle(iterator, numReps = 2, _ == 2) == Some(1 -> 3))
    }

    test("detectCycle — возвращает None если цикла нет") {
      assert(CycleOps.detectCycle(Iterator(1, 2, 3), numReps = 2).isEmpty)
    }

    test("detectCycle supports zero and one required repetitions") {
      assert(CycleOps.detectCycle(Iterator(1, 2, 1), numReps = 0) == Some(0 -> 2))
      assert(CycleOps.detectCycle(Iterator(0, 1, 2, 1, 2), numReps = 1) == Some(1 -> 2))
    }

    test("detectCycle selects the later candidate when an earlier repeat is not a cycle") {
      // With numReps=2 a short false period-1 window (1,1) can match; require 3 reps
      // so the real cycle 1,2 starting at index 2 is selected instead.
      val values = Iterator(1, 1, 1, 2, 1, 2, 1, 2, 1, 2)

      assert(CycleOps.detectCycle(values, numReps = 3) == Some(2 -> 2))
    }

    test("detectCycle rejects a negative repetition count") {
      assertThrows[IllegalArgumentException](CycleOps.detectCycle(Iterator(1, 1), numReps = -1))
    }

    test("floyd / brent detect functional cycles") {
      // sequence: 0,1,2,3,4,2,3,4,...  mu=2, lambda=3
      val f: Int => Int = n => if n < 4 then n + 1 else 2
      assert(CycleOps.floyd(0, f) == (2, 3))
      assert(CycleOps.brent(0, f) == (2, 3))
    }

    test("cycledEquivalentIterations") {
      assert(CycleOps.cycledEquivalentIterations(start = 5, cycle = 7, target = 100) == 9)
    }

    test("cycledEquivalentValue — учитывает рост на каждом периоде") {
      val result = CycleOps.cycledEquivalentValue(start = 2, cycle = 3, target = 14, f = n => n * 10)

      assert(result == 140L)
    }

    test("cycledEquivalentValue — передаёт в функцию Long-итерации") {
      val start = Int.MaxValue.toLong + 10L

      assert(CycleOps.cycledEquivalentValue(start, cycle = 3, target = start + 9, f = identity) == start + 9)
    }
  }
end CycleOpsTest
