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
      assert(Interval.empty.toString == "[]")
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
      assert(set.toString == "{}")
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
      assert(set.span == Some(Interval.closed(1L, 25L)))
      assert(IntervalSet.span(IntervalSet.empty).isEmpty)
      assert(IntervalSet.empty.span.isEmpty)
    }

    // ======================================================================
    // Queries, canonical form, splits
    // ======================================================================
    test("Interval.nonEmpty / toOption / point") {
      assert(!Interval.empty.nonEmpty)
      assert(Interval.empty.toOption.isEmpty)
      assert(Interval.closed(1L, 2L).nonEmpty)
      assert(Interval.closed(1L, 2L).toOption.isDefined)

      val point = Interval.point(5L)
      assert(point == Interval.closed(5L, 5L))
      assert(point.contains(5L))
      assert(point.length == 1L)
    }

    test("Interval.contains(interval) is the dual of subsetOf") {
      val outer = Interval.closed(1L, 10L)
      val inner = Interval.closed(2L, 4L)

      assert(outer.contains(inner))
      assert(inner.subsetOf(outer))
      assert(outer.contains(Interval.empty))
      assert(Interval.empty.contains(Interval.empty))
      assert(!Interval.empty.contains(Interval.point(1L)))
      assert(Interval.closed(1L, 5L).contains(Interval.open(1L, 5L)))
      assert(!Interval.open(1L, 5L).contains(Interval.closed(1L, 5L)))
      assert(Interval.open(1L, 2L).subsetOf(Interval.closed(0L, 3L)))
      assert(!Interval.closed(10L, 20L).contains(Interval.open(1L, 2L)))
    }

    test("Interval.relationTo — open endpoints lie outside the interval") {
      val closed = Interval.closed(1L, 10L)
      assert(closed.relationTo(0L) == RelativePosition.Before)
      assert(closed.relationTo(1L) == RelativePosition.Inside)
      assert(closed.relationTo(10L) == RelativePosition.Inside)
      assert(closed.relationTo(11L) == RelativePosition.After)

      val open = Interval.open(5L, 10L)
      assert(open.relationTo(5L) == RelativePosition.Before)
      assert(open.relationTo(6L) == RelativePosition.Inside)
      assert(open.relationTo(10L) == RelativePosition.After)

      assert(Interval.open(1L, 2L).relationTo(1L) == RelativePosition.Before)
      assert(Interval.open(1L, 2L).relationTo(2L) == RelativePosition.After)
      assert(Interval.leftClosed(5L, 10L).relationTo(5L) == RelativePosition.Inside)
      assert(Interval.leftClosed(5L, 10L).relationTo(10L) == RelativePosition.After)
      assert(Interval.rightClosed(5L, 10L).relationTo(5L) == RelativePosition.Before)
      assert(Interval.rightClosed(5L, 10L).relationTo(10L) == RelativePosition.Inside)
      assert(Interval.empty.relationTo(5L) == RelativePosition.Before)
    }

    test("Interval.min / max — extreme contained points, not the written bounds") {
      assert(Interval.closed(1L, 5L).min.contains(1L))
      assert(Interval.closed(1L, 5L).max.contains(5L))
      assert(Interval.open(1L, 5L).min.contains(2L))
      assert(Interval.open(1L, 5L).max.contains(4L))
      assert(Interval.leftClosed(1L, 5L).max.contains(4L))
      assert(Interval.rightClosed(1L, 5L).min.contains(2L))
      assert(Interval.empty.min.isEmpty)
      assert(Interval.empty.max.isEmpty)
      assert(Interval.open(1L, 2L).min.isEmpty)
      assert(Interval.point(Long.MaxValue).max.contains(Long.MaxValue))
      assert(Interval.point(Long.MinValue).min.contains(Long.MinValue))
    }

    test("Interval.canonical — rewrites the contained points as a closed interval") {
      assert(Interval.open(1L, 5L).canonical == Interval.closed(2L, 4L))
      assert(Interval.rightClosed(1L, 5L).canonical == Interval.closed(2L, 5L))
      assert(Interval.leftClosed(1L, 5L).canonical == Interval.closed(1L, 4L))
      assert(Interval.closed(1L, 5L).canonical == Interval.closed(1L, 5L))
      assert(Interval.open(1L, 2L).canonical.isEmpty)
      assert(Interval.empty.canonical.isEmpty)
    }

    test("Interval.lengthBig — counts the full Long domain") {
      val huge = Interval.closed(Long.MinValue, Long.MaxValue)

      assert(huge.lengthBig == BigInt(2).pow(64))
      assert(Interval.open(1L, 2L).lengthBig == BigInt(0))
      assert(Interval.empty.lengthBig == BigInt(0))
    }

    test("Interval.iterator — yields contained points and nothing for an empty span") {
      assert(Interval.closed(1L, 3L).iterator.toList == List(1L, 2L, 3L))
      assert(Interval.open(1L, 5L).iterator.toList == List(2L, 3L, 4L))
      assert(Interval.point(7L).iterator.toList == List(7L))
      assert(Interval.empty.iterator.isEmpty)
      assert(Interval.open(1L, 2L).iterator.isEmpty)
    }

    test("Interval.splitBefore / splitAfter — partition on a lattice point") {
      val interval = Interval.closed(1L, 10L)

      assert(interval.splitBefore(5L) == (Interval.leftClosed(1L, 5L), Interval.closed(5L, 10L)))
      assert(interval.splitAfter(5L) == (Interval.closed(1L, 5L), Interval.rightClosed(5L, 10L)))
      assert(interval.splitBefore(1L) == (Interval.empty, interval))
      assert(interval.splitAfter(10L) == (interval, Interval.empty))
      assert(interval.splitBefore(0L) == (Interval.empty, interval))
      assert(interval.splitAfter(11L) == (interval, Interval.empty))
      assert(interval.below(5L) == Interval.leftClosed(1L, 5L))
      assert(interval.atMost(5L) == Interval.closed(1L, 5L))
      assert(interval.atLeast(5L) == Interval.closed(5L, 10L))
      assert(interval.above(5L) == Interval.rightClosed(5L, 10L))
      assert(interval.below(1L).isEmpty)
      assert(interval.atMost(0L).isEmpty)
      assert(interval.atLeast(11L).isEmpty)
      assert(interval.above(10L).isEmpty)

      val (left, right) = interval.splitBefore(5L)
      assert(left.union(right) == List(interval))
    }

    test("Interval.splitBefore — keeps original outer bounds and drops sides with no points") {
      val open = Interval.open(1L, 5L)

      assert(open.splitBefore(3L) == (Interval.open(1L, 3L), Interval.leftClosed(3L, 5L)))
      assert(open.splitBefore(2L) == (Interval.empty, Interval.leftClosed(2L, 5L)))
      assert(Interval.open(1L, 10L).below(5L) == Interval.open(1L, 5L))
      assert(Interval.open(1L, 10L).atMost(5L) == Interval.rightClosed(1L, 5L))
      assert(Interval.open(1L, 10L).atLeast(5L) == Interval.leftClosed(5L, 10L))
      assert(Interval.open(1L, 10L).above(5L) == Interval.open(5L, 10L))
      assert(Interval.open(1L, 2L).splitBefore(2L) == (Interval.empty, Interval.empty))
      assert(Interval.empty.splitAfter(1L) == (Interval.empty, Interval.empty))
      assert(Interval.point(5L).splitBefore(5L) == (Interval.empty, Interval.point(5L)))
      assert(Interval.point(5L).splitAfter(5L) == (Interval.point(5L), Interval.empty))
      assert(Interval.point(Long.MaxValue).splitBefore(Long.MaxValue) == (Interval.empty, Interval.point(Long.MaxValue)))
      assert(Interval.point(Long.MaxValue).splitAfter(Long.MaxValue) == (Interval.point(Long.MaxValue), Interval.empty))
      assert(Interval.point(Long.MinValue).below(Long.MinValue).isEmpty)
      assert(Interval.point(Long.MinValue).atLeast(Long.MinValue) == Interval.point(Long.MinValue))
      assert(Interval.point(Long.MaxValue).above(Long.MaxValue).isEmpty)
      assert(Interval.point(Long.MaxValue).atMost(Long.MaxValue) == Interval.point(Long.MaxValue))
    }

    test("Interval.adjacentTo / gap / hull") {
      assert(Interval.closed(1L, 3L).adjacentTo(Interval.closed(4L, 6L)))
      assert(Interval.closed(4L, 6L).adjacentTo(Interval.closed(1L, 3L)))
      assert(!Interval.closed(1L, 3L).adjacentTo(Interval.closed(6L, 8L)))
      assert(Interval.closed(1L, 5L).adjacentTo(Interval.open(5L, 8L)))
      assert(!Interval.leftClosed(1L, 5L).adjacentTo(Interval.rightClosed(5L, 8L)))
      assert(!Interval.empty.adjacentTo(Interval.point(1L)))
      assert(Interval.closed(Long.MaxValue - 1L, Long.MaxValue - 1L).adjacentTo(Interval.point(Long.MaxValue)))
      assert(!Interval.point(Long.MaxValue).adjacentTo(Interval.point(Long.MinValue)))

      assert(Interval.closed(1L, 3L).gap(Interval.closed(6L, 8L)) == Some(Interval.open(3L, 6L)))
      assert(Interval.closed(6L, 8L).gap(Interval.closed(1L, 3L)) == Some(Interval.open(3L, 6L)))
      assert(Interval.closed(1L, 3L).gap(Interval.closed(4L, 6L)).isEmpty)
      assert(Interval.closed(1L, 5L).gap(Interval.closed(3L, 8L)).isEmpty)
      assert(Interval.leftClosed(1L, 5L).gap(Interval.rightClosed(5L, 8L)) == Some(Interval.point(5L)))
      assert(Interval.empty.gap(Interval.closed(1L, 3L)).isEmpty)
      assert(Interval.point(Long.MinValue).gap(Interval.point(Long.MaxValue)) == Some(Interval.open(Long.MinValue, Long.MaxValue)))

      assert(Interval.closed(1L, 2L).hull(Interval.closed(4L, 5L)) == Interval.closed(1L, 5L))
      assert(Interval.empty.hull(Interval.closed(1L, 2L)) == Interval.closed(1L, 2L))
      assert(Interval.open(1L, 3L).hull(Interval.leftClosed(10L, 12L)) == Interval.open(1L, 12L))
      assert(Interval.point(Long.MinValue).hull(Interval.point(Long.MaxValue)) == Interval.closed(Long.MinValue, Long.MaxValue))
    }

    test("Interval.splitAround — labels the overlap and both remnants") {
      assert(Interval.closed(1L, 10L).splitAround(Interval.closed(4L, 6L)) == Interval.Split(
        Interval.leftClosed(1L, 4L),
        Interval.closed(4L, 6L),
        Interval.rightClosed(6L, 10L)
      ))
      assert(Interval.closed(1L, 10L).splitAround(Interval.closed(0L, 3L)) == Interval.Split(
        Interval.empty,
        Interval.closed(1L, 3L),
        Interval.rightClosed(3L, 10L)
      ))
      assert(Interval.closed(1L, 3L).splitAround(Interval.closed(10L, 12L)) == Interval.Split(
        Interval.closed(1L, 3L),
        Interval.empty,
        Interval.empty
      ))
      assert(Interval.closed(10L, 12L).splitAround(Interval.closed(1L, 3L)) == Interval.Split(
        Interval.empty,
        Interval.empty,
        Interval.closed(10L, 12L)
      ))
      assert(Interval.closed(2L, 3L).splitAround(Interval.closed(1L, 10L)) == Interval.Split(
        Interval.empty,
        Interval.closed(2L, 3L),
        Interval.empty
      ))
      assert(Interval.closed(1L, 5L).splitAround(Interval.empty) == Interval.Split(Interval.closed(1L, 5L), Interval.empty, Interval.empty))
      assert(Interval.empty.splitAround(Interval.closed(1L, 2L)) == Interval.Split(Interval.empty, Interval.empty, Interval.empty))
    }

    test("Interval.difference — drops a remnant that contains no lattice point") {
      assert(Interval.leftClosed(1L, 5L).difference(Interval.closed(1L, 4L)) == Nil)
      assert(Interval.closed(5L, 10L).difference(Interval.rightClosed(5L, 8L)) == List(
        Interval.point(5L),
        Interval.rightClosed(8L, 10L)
      ))
    }

    test("Interval.reflect — swaps sides and keeps each bound kind with its value") {
      assert(Interval.closed(1L, 5L).reflect(0L) == Interval.closed(-5L, -1L))
      assert(Interval.closed(1L, 5L).reflect(10L) == Interval.closed(5L, 9L))
      assert(Interval.open(1L, 5L).reflect(0L) == Interval.open(-5L, -1L))
      assert(Interval.leftClosed(1L, 5L).reflect(0L) == Interval.rightClosed(-5L, -1L))
      assert(Interval.empty.reflect(3L) == Interval.empty)
      assertThrows[ArithmeticException] {
        Interval.point(Long.MinValue).reflect(0L)
      }
    }

    test("Interval.grow / shrink — move both bounds and reject a negative distance") {
      assert(Interval.closed(1L, 5L).grow(1L) == Interval.closed(0L, 6L))
      assert(Interval.open(1L, 5L).grow(1L) == Interval.open(0L, 6L))
      assert(Interval.open(1L, 2L).grow(1L) == Interval.open(0L, 3L))
      assert(Interval.closed(1L, 5L).grow(0L) == Interval.closed(1L, 5L))
      assert(Interval.empty.grow(2L) == Interval.empty)
      assert(Interval.closed(1L, 5L).shrink(1L) == Interval.closed(2L, 4L))
      assert(Interval.closed(1L, 5L).shrink(3L).isEmpty)
      assert(Interval.open(1L, 4L).shrink(1L).isEmpty)
      assert(Interval.closed(1L, 5L).shrink(0L) == Interval.closed(1L, 5L))
      assert(Interval.empty.shrink(1L) == Interval.empty)
      assertThrows[IllegalArgumentException] {
        Interval.closed(1L, 5L).grow(-1L)
      }
      assertThrows[IllegalArgumentException] {
        Interval.empty.shrink(-1L)
      }
      assertThrows[ArithmeticException] {
        Interval.point(Long.MinValue).shrink(1L)
      }
    }

    // ======================================================================
    // IntervalSet queries
    // ======================================================================
    test("IntervalSet.lengthBig — sums ranges whose total does not fit in Long") {
      val huge = Interval.closed(Long.MinValue, Long.MaxValue)
      assert(IntervalSet.single(huge).lengthBig == BigInt(2).pow(64))

      val overflowingSum = IntervalSet(
        Interval.closed(-Long.MaxValue, -1L),
        Interval.closed(1L, 1L)
      )
      assert(overflowingSum.lengthBig == BigInt(Long.MaxValue) + 1)
    }

    test("IntervalSet.reflect — mirrors every component and restores ascending order") {
      val set = IntervalSet.fromRanges(1L -> 3L, 10L -> 12L)
      assert(set.reflect(0L).toList == List(Interval.closed(-12L, -10L), Interval.closed(-3L, -1L)))
      assert(set.reflect(10L).toList == List(Interval.closed(-2L, 0L), Interval.closed(7L, 9L)))
      assert(IntervalSet.empty.reflect(3L).isEmpty)

      val open = IntervalSet(Interval.leftClosed(1L, 5L))
      assert(open.reflect(0L).toList == List(Interval.rightClosed(-5L, -1L)))
    }

    test("IntervalSet.splitBefore / splitAfter — cut every component") {
      val set = IntervalSet.fromRanges(1L -> 10L, 20L -> 30L)

      val (beforeLeft, beforeRight) = set.splitBefore(6L)
      assert(beforeLeft.toList == List(Interval.leftClosed(1L, 6L)))
      assert(beforeRight.toList == List(Interval.closed(6L, 10L), Interval.closed(20L, 30L)))

      val (afterLeft, afterRight) = set.splitAfter(25L)
      assert(afterLeft.toList == List(Interval.closed(1L, 10L), Interval.closed(20L, 25L)))
      assert(afterRight.toList == List(Interval.rightClosed(25L, 30L)))

      val (holeLeft, holeRight) = set.splitBefore(15L)
      assert(holeLeft.toList == List(Interval.closed(1L, 10L)))
      assert(holeRight.toList == List(Interval.closed(20L, 30L)))
      assert(set.splitBefore(0L)._1.isEmpty)
      assert(set.splitBefore(0L)._2.toList == set.toList)
      assert(set.splitAfter(100L)._2.isEmpty)
      assert(set.below(6L).toList == List(Interval.leftClosed(1L, 6L)))
      assert(set.atMost(6L).toList == List(Interval.closed(1L, 6L)))
      assert(set.atLeast(25L).toList == List(Interval.closed(25L, 30L)))
      assert(set.above(25L).toList == List(Interval.rightClosed(25L, 30L)))
      assert(set.atMost(15L).toList == List(Interval.closed(1L, 10L)))
      assert(set.atLeast(15L).toList == List(Interval.closed(20L, 30L)))
      assert(set.below(0L).isEmpty)
      assert(set.above(100L).isEmpty)
      assert(IntervalSet.empty.below(1L).isEmpty)
    }

    test("IntervalSet.holes / componentAt / complement") {
      val set = IntervalSet.fromRanges(1L -> 3L, 6L -> 8L, 10L -> 10L)
      assert(set.holes.toList == List(Interval.open(3L, 6L), Interval.open(8L, 10L)))
      assert(IntervalSet.fromRanges(1L -> 3L, 4L -> 6L).holes.isEmpty)

      assert(set.componentAt(2L) == Some(Interval.closed(1L, 3L)))
      assert(set.componentAt(8L) == Some(Interval.closed(6L, 8L)))
      assert(set.componentAt(10L) == Some(Interval.point(10L)))
      assert(set.componentAt(4L).isEmpty)
      assert(set.componentAt(9L).isEmpty)
      assert(IntervalSet.empty.componentAt(1L).isEmpty)

      val openSet = IntervalSet(Interval.open(1L, 5L), Interval.closed(10L, 12L))
      assert(openSet.componentAt(1L).isEmpty)
      assert(openSet.componentAt(2L) == Some(Interval.open(1L, 5L)))
      assert(openSet.componentAt(5L).isEmpty)
      assert(openSet.componentAt(10L) == Some(Interval.closed(10L, 12L)))
      assert(openSet.holes.toList == List(Interval.leftClosed(5L, 10L)))

      val universe = Interval.closed(1L, 12L)
      val covered = IntervalSet.fromRanges(3L -> 5L, 8L -> 10L)
      assert(covered.complement(universe) == IntervalSet.complement(covered, universe))
      assert(IntervalSet.empty.complement(universe) == IntervalSet.single(universe))
      assert(covered.complement(Interval.empty).isEmpty)
    }
  }
end IntervalsTest
