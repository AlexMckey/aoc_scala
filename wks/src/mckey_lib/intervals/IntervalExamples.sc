import mckey_lib.intervals.*

val intervalExamples = {
  println("=== Boundary types and discrete lengths ===")

  val closed = Interval.closed(1, 5)
  val open = Interval.open(1, 5)
  val leftClosed = Interval.leftClosed(1, 5)
  val rightClosed = Interval.rightClosed(1, 5)

  List(closed, open, leftClosed, rightClosed).foreach: interval =>
    println(s"$interval has length ${interval.length}")

  println(s"$closed contains 1: ${closed.contains(1)}")
  println(s"$open contains 1: ${open.contains(1)}")
  println(s"Invalid closed interval: ${Interval.closed(5, 1)}")

  println("\n=== Interval algebra ===")

  val first = Interval.closed(1, 6)
  val second = Interval.leftClosed(4, 9)
  val touching = Interval.closed(7, 10)

  println(s"Intersection: ${first.intersection(second)}")
  println(s"Union: ${first.union(second)}")
  println(s"Difference first - second: ${first.difference(second)}")
  println(s"Adjacent integer intervals merge: ${first.union(touching)}")
  println(s"first contains [2,4]: ${first.contains(Interval.closed(2, 4))}")
  println(s"[2,4] is a subset of first: ${Interval.closed(2, 4).subsetOf(first)}")

  val (below, above) = first.splitBefore(4)
  println(s"Split before 4: $below and $above")
  println(s"At most 4: ${first.atMost(4)}")
  println(s"Canonical (1, 5): ${Interval.open(1, 5).canonical}")

  println("\n=== Normalized interval sets ===")

  val occupied = IntervalSet(
    Interval.closed(10, 15),
    Interval.closed(1, 3),
    Interval.closed(4, 8),
    Interval.open(20, 23)
  )
  val blocked = IntervalSet.fromRanges(2L -> 5L, 12L -> 13L)
  val universe = Interval.closed(0, 25)

  println(s"Merged set: $occupied")
  println(s"Total discrete length: ${occupied.length}")
  println(s"Add [16,19]: ${occupied + Interval.closed(16, 19)}")
  println(s"Remove [6,12]: ${occupied - Interval.closed(6, 12)}")
  println(s"Union with blocked: ${occupied ++ blocked}")
  println(s"Intersection with blocked: ${occupied.intersection(blocked)}")
  println(s"Difference from blocked: ${occupied.difference(blocked)}")
  println(s"Complement inside $universe: ${occupied.complement(universe)}")
  println(s"Span: ${occupied.span}")
  println(s"Holes: ${occupied.holes}")

  println("\n=== Overflow-safe length ===")

  val huge = Interval.closed(Long.MinValue, Long.MaxValue)
  println(s"Exact BigInt length: ${huge.lengthBig}")
}
