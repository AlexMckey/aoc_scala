package mckey_lib.intervals

import utest.*

object IntervalsTest extends TestSuite:
  private val Low = 1L
  private val Mid = 3L
  private val High = 5L
  private val Outside = 10L

  val tests = Tests {
    // ======================================================================
    // Interval factories / emptiness / contains
    // ======================================================================
    test("Interval.closed — создаёт закрытый интервал и включает обе границы") {
      val interval = Interval.closed(Low, High)

      assert(!interval.isEmpty)
      assert(interval.contains(Low))
      assert(interval.contains(Mid))
      assert(interval.contains(High))
      assert(!interval.contains(Outside))
    }

    test("Interval.open — создаёт открытый интервал и исключает обе границы") {
      val interval = Interval.open(Low, High)

      assert(interval.contains(2L))
      assert(interval.contains(4L))
      assert(!interval.contains(Low))
      assert(!interval.contains(High))
    }

    test("Interval.leftClosed / rightClosed — корректно обрабатывают полуоткрытые границы") {
      val leftClosed = Interval.leftClosed(Low, High)
      val rightClosed = Interval.rightClosed(Low, High)

      assert(leftClosed.contains(Low))
      assert(!leftClosed.contains(High))
      assert(!rightClosed.contains(Low))
      assert(rightClosed.contains(High))
    }

    test("Interval factories — создают Empty для некорректных границ") {
      assert(Interval.closed(High, Low).isEmpty)
      assert(Interval.open(Low, Low).isEmpty)
      assert(Interval.leftClosed(Low, Low).isEmpty)
      assert(Interval.rightClosed(Low, Low).isEmpty)
      assert(Interval.empty.isEmpty)
    }

    test("Interval.length — считает дискретную длину с учётом открытости границ") {
      assert(Interval.closed(1L, 5L).length == 5L)
      assert(Interval.open(1L, 5L).length == 3L)
      assert(Interval.leftClosed(1L, 5L).length == 4L)
      assert(Interval.rightClosed(1L, 5L).length == 4L)
      assert(Interval.empty.length == 0L)
    }

    test("Interval.length — отклоняет длину вне диапазона Long") {
      val huge = Interval.closed(Long.MinValue, Long.MaxValue)

      assertThrows[ArithmeticException] {
        huge.length
      }
    }

    test("Interval.toString — отображает типы границ") {
      assert(Interval.closed(1L, 5L).toString == "[1, 5]")
      assert(Interval.open(1L, 5L).toString == "(1, 5)")
      assert(Interval.leftClosed(1L, 5L).toString == "[1, 5)")
      assert(Interval.rightClosed(1L, 5L).toString == "(1, 5]")
      assert(Interval.empty.toString == "∅")
    }

    // ======================================================================
    // Interval relations
    // ======================================================================
    test("Interval.intersects — находит пересечение закрытых интервалов") {
      val left = Interval.closed(1L, 5L)
      val right = Interval.closed(5L, 8L)
      val disjoint = Interval.closed(6L, 9L)

      assert(left.intersects(right))
      assert(!Interval.closed(1L, 4L).intersects(disjoint))
    }

    test("Interval.intersects — учитывает открытые границы в общей точке") {
      val closedTouch = Interval.closed(1L, 5L)
      val openTouch = Interval.open(5L, 8L)
      val bothClosed = Interval.closed(5L, 8L)

      assert(!closedTouch.intersects(openTouch))
      assert(closedTouch.intersects(bothClosed))
    }

    test("Interval.intersection — возвращает общую часть с корректными границами") {
      val left = Interval.leftClosed(1L, 6L)
      val right = Interval.rightClosed(3L, 8L)

      val result = left.intersection(right)

      assert(result == Interval.open(3L, 6L))
      assert(result.contains(4L))
      assert(!result.contains(3L))
      assert(!result.contains(6L))
    }

    test("Interval.intersection — возвращает Empty для непересекающихся интервалов") {
      val result = Interval.closed(1L, 3L).intersection(Interval.closed(5L, 7L))

      assert(result.isEmpty)
    }

    test("Interval.subsetOf — проверяет вложенность с учётом границ") {
      assert(Interval.open(1L, 5L).subsetOf(Interval.closed(1L, 5L)))
      assert(Interval.closed(2L, 4L).subsetOf(Interval.open(1L, 5L)))
      assert(!Interval.closed(1L, 5L).subsetOf(Interval.open(1L, 5L)))
      assert(Interval.empty.subsetOf(Interval.closed(1L, 5L)))
    }

    test("Interval.intervalOrdering — сортирует Empty первым, затем по нижней границе") {
      val intervals = List(
        Interval.closed(5L, 6L),
        Interval.open(1L, 3L),
        Interval.empty,
        Interval.closed(1L, 2L)
      )

      val sorted = intervals.sorted(using Interval.intervalOrdering)

      assert(sorted == List(Interval.empty, Interval.closed(1L, 2L), Interval.open(1L, 3L), Interval.closed(5L, 6L)))
    }

    // ======================================================================
    // Interval.union / difference
    // ======================================================================
    test("Interval.union — объединяет пересекающиеся интервалы") {
      val result = Interval.closed(1L, 5L).union(Interval.closed(3L, 8L))

      assert(result == List(Interval.closed(1L, 8L)))
    }

    test("Interval.union — объединяет смежные закрытые интервалы") {
      val result = Interval.closed(1L, 3L).union(Interval.closed(4L, 6L))

      assert(result == List(Interval.closed(1L, 6L)))
    }

    test("Interval.union — не переполняется при проверке смежности около Long.MaxValue") {
      val left = Interval.closed(Long.MaxValue, Long.MaxValue)
      val right = Interval.closed(Long.MinValue, Long.MinValue)

      assert(left.union(right) == List(right, left))
    }

    test("Interval.union — оставляет раздельные интервалы отсортированными") {
      val result = Interval.closed(10L, 12L).union(Interval.closed(1L, 3L))

      assert(result == List(Interval.closed(1L, 3L), Interval.closed(10L, 12L)))
    }

    test("Interval.difference — вырезает середину и возвращает две части") {
      val result = Interval.closed(1L, 10L).difference(Interval.closed(4L, 6L))

      assert(result == List(Interval.leftClosed(1L, 4L), Interval.rightClosed(6L, 10L)))
    }

    test("Interval.difference — вырезает левый край") {
      val result = Interval.closed(1L, 10L).difference(Interval.leftClosed(1L, 4L))

      assert(result == List(Interval.closed(4L, 10L)))
    }

    test("Interval.difference — возвращает исходный интервал без пересечения") {
      val source = Interval.closed(1L, 3L)
      val result = source.difference(Interval.closed(5L, 7L))

      assert(result == List(source))
    }

    // ======================================================================
    // IntervalSet creation / properties
    // ======================================================================
    test("IntervalSet.empty — создаёт пустой набор") {
      val set = IntervalSet.empty

      assert(set.isEmpty)
      assert(!set.nonEmpty)
      assert(set.size == 0)
      assert(set.length == 0L)
      assert(set.toList == Nil)
      assert(set.toString == "∅")
    }

    test("IntervalSet.single — игнорирует пустой интервал") {
      assert(IntervalSet.single(Interval.empty).isEmpty)
      assert(IntervalSet.single(Interval.closed(1L, 3L)).toList == List(Interval.closed(1L, 3L)))
    }

    test("IntervalSet.fromRanges — создаёт закрытые интервалы и сливает смежные") {
      val set = IntervalSet.fromRanges(1L -> 3L, 4L -> 6L, 10L -> 12L)

      assert(set.toList == List(Interval.closed(1L, 6L), Interval.closed(10L, 12L)))
      assert(set.size == 2)
      assert(set.length == 9L)
    }

    test("IntervalSet.length — отклоняет сумму вне диапазона Long") {
      val set = IntervalSet.single(Interval.closed(Long.MinValue, Long.MaxValue))

      assertThrows[ArithmeticException] {
        set.length
      }

      val overflowingSum = IntervalSet(
        Interval.closed(-Long.MaxValue, -1L),
        Interval.closed(1L, 1L)
      )
      assertThrows[ArithmeticException] {
        overflowingSum.length
      }
    }

    test("IntervalSet.apply — сливает интервалы при создании") {
      val set = IntervalSet(Interval.closed(5L, 8L), Interval.closed(1L, 6L))

      assert(set.toList == List(Interval.closed(1L, 8L)))
    }

    test("IntervalSet.contains — проверяет точки во всех интервалах") {
      val set = IntervalSet.fromRanges(1L -> 3L, 10L -> 12L)

      assert(set.contains(2L))
      assert(set.contains(11L))
      assert(!set.contains(5L))
    }

    test("IntervalSet.toVector / iterator — возвращают интервалы в нормализованном порядке") {
      val set = IntervalSet.fromRanges(10L -> 12L, 1L -> 3L)
      val expected = Vector(Interval.closed(1L, 3L), Interval.closed(10L, 12L))

      assert(set.toVector == expected)
      assert(set.iterator.toVector == expected)
    }

    // ======================================================================
    // IntervalSet operations
    // ======================================================================
    test("IntervalSet.add / + — добавляет и сливает интервалы") {
      val set = IntervalSet.single(Interval.closed(1L, 3L))
      val result = set.add(Interval.closed(4L, 6L)) + Interval.closed(10L, 12L)

      assert(result.toList == List(Interval.closed(1L, 6L), Interval.closed(10L, 12L)))
    }

    test("IntervalSet.remove / - — удаляет интервал из набора") {
      val set = IntervalSet.fromRanges(1L -> 10L)
      val result = set.remove(Interval.closed(4L, 6L)) - Interval.closed(1L, 2L)

      assert(result.toList == List(Interval.open(2L, 4L), Interval.rightClosed(6L, 10L)))
    }

    test("IntervalSet.intersects — определяет пересечение наборов") {
      val left = IntervalSet.fromRanges(1L -> 3L, 10L -> 12L)
      val touching = IntervalSet.fromRanges(3L -> 5L)
      val disjoint = IntervalSet.fromRanges(5L -> 7L)

      assert(left.intersects(touching))
      assert(!left.intersects(disjoint))
    }

    test("IntervalSet.intersection / ∩ — возвращает пересечение наборов") {
      val left = IntervalSet.fromRanges(1L -> 8L, 20L -> 30L)
      val right = IntervalSet.fromRanges(5L -> 10L, 25L -> 40L)

      val result = left.intersection(right)
      val symbolic = left ∩ right
      val expected = List(Interval.closed(5L, 8L), Interval.closed(25L, 30L))

      assert(result.toList == expected)
      assert(symbolic.toList == expected)
    }

    test("IntervalSet.union / ++ — объединяет два набора") {
      val left = IntervalSet.fromRanges(1L -> 3L, 20L -> 22L)
      val right = IntervalSet.fromRanges(4L -> 6L, 10L -> 12L)

      val result = left.union(right)
      val symbolic = left ++ right
      val expected = List(Interval.closed(1L, 6L), Interval.closed(10L, 12L), Interval.closed(20L, 22L))

      assert(result.toList == expected)
      assert(symbolic.toList == expected)
    }

    test("IntervalSet.difference / \\ — вычитает набор интервалов") {
      val left = IntervalSet.fromRanges(1L -> 10L, 20L -> 30L)
      val right = IntervalSet.fromRanges(3L -> 5L, 25L -> 28L)

      val result = left.difference(right)
      val symbolic = left \ right
      val expected = List(
        Interval.leftClosed(1L, 3L),
        Interval.rightClosed(5L, 10L),
        Interval.leftClosed(20L, 25L),
        Interval.rightClosed(28L, 30L)
      )

      assert(result.toList == expected)
      assert(symbolic.toList == expected)
    }

    test("IntervalSet.complement — возвращает дополнение внутри universe") {
      val set = IntervalSet.fromRanges(3L -> 5L, 8L -> 10L)
      val result = IntervalSet.complement(set, Interval.closed(1L, 12L))

      assert(result.toList == List(Interval.leftClosed(1L, 3L), Interval.open(5L, 8L), Interval.rightClosed(10L, 12L)))
    }

    test("IntervalSet.complement — для пустого набора возвращает весь universe") {
      val result = IntervalSet.complement(IntervalSet.empty, Interval.closed(1L, 5L))

      assert(result.toList == List(Interval.closed(1L, 5L)))
    }

    test("IntervalSet.span — возвращает общий охватывающий интервал") {
      val set = IntervalSet.fromRanges(10L -> 12L, 1L -> 3L, 20L -> 25L)

      assert(IntervalSet.span(set) == Some(Interval.closed(1L, 25L)))
      assert(IntervalSet.span(IntervalSet.empty).isEmpty)
    }
  }
end IntervalsTest
