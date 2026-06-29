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

    test("cycledEquivalentIterations") {
      assert(CycleOps.cycledEquivalentIterations(start = 5, cycle = 7, target = 100) == 9)
    }

    test("cycledEquivalentValue — учитывает рост на каждом периоде") {
      val result = CycleOps.cycledEquivalentValue(start = 2, cycle = 3, target = 14, f = n => n * 10)

      assert(result == 140L)
    }
  }
end CycleOpsTest
