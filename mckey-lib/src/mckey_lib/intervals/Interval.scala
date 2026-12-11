package mckey_lib.intervals

enum BoundaryType derives CanEqual:
  case Open, Closed

case class Boundary(value: Long, boundaryType: BoundaryType)

enum RelativePosition derives CanEqual:
  case Before, Inside, After

sealed trait Interval derives CanEqual:
  def isEmpty: Boolean = this match
    case Empty => true
    case _     => false

  def nonEmpty: Boolean = !isEmpty

  def toOption: Option[NonEmpty] = this match
    case Empty       => None
    case ne: NonEmpty => Some(ne)

  def contains(point: Long): Boolean = this match
    case Empty => false
    case NonEmpty(low, high) =>
      val lowCheck = if low.boundaryType == BoundaryType.Open then point > low.value else point >= low.value
      val highCheck = if high.boundaryType == BoundaryType.Open then point < high.value else point <= high.value
      lowCheck && highCheck

  /** Whether `that` lies entirely inside this interval (`that ⊆ this`).
   *  Dual of [[subsetOf]]: `a.contains(b)` iff `b.subsetOf(a)`.
   *  Bound containment, so a length-zero interval is not contained in a disjoint range.
   */
  def contains(that: Interval): Boolean = that.subsetOf(this)

  /** Smallest contained lattice point. `None` when this interval contains none. */
  def min: Option[Long] = Interval.latticeSpan(this).map(_._1)

  /** Largest contained lattice point. `None` when this interval contains none. */
  def max: Option[Long] = Interval.latticeSpan(this).map(_._2)

  def length: Long = this match
    case Empty => 0L
    case NonEmpty(low, high) =>
      val base = Math.subtractExact(high.value, low.value)
      val modifier = (low.boundaryType, high.boundaryType) match
        case (BoundaryType.Open, BoundaryType.Open)     => -1L
        case (BoundaryType.Closed, BoundaryType.Closed) => 1L
        case _                                          => 0L
      Math.addExact(base, modifier)

  /** Same count as [[length]], as `BigInt`, so the full `Long` domain does not overflow. */
  def lengthBig: BigInt = this match
    case Empty => BigInt(0)
    case NonEmpty(low, high) =>
      val base = BigInt(high.value) - BigInt(low.value)
      val modifier = (low.boundaryType, high.boundaryType) match
        case (BoundaryType.Open, BoundaryType.Open)     => BigInt(-1)
        case (BoundaryType.Closed, BoundaryType.Closed) => BigInt(1)
        case _                                          => BigInt(0)
      base + modifier

  /** Closed interval of the contained lattice points, or [[Empty]] when there are none.
   *  `(1, 5)` becomes `[2, 4]`.
   */
  def canonical: Interval = Interval.latticeSpan(this) match
    case Some(low, high) => Interval.closed(low, high)
    case None            => Empty

  def intersects(that: Interval): Boolean = (this, that) match
    case (Empty, _) | (_, Empty) => false
    case (NonEmpty(l1, h1), NonEmpty(l2, h2)) =>
      val maxLow = if l1.value >= l2.value then l1 else l2
      val minHigh = if h1.value <= h2.value then h1 else h2

      if maxLow.value < minHigh.value then true
      else if maxLow.value == minHigh.value then
        maxLow.boundaryType == BoundaryType.Closed && minHigh.boundaryType == BoundaryType.Closed
      else false

  def intersection(that: Interval): Interval = (this, that) match
    case (Empty, _) | (_, Empty) => Empty
    case (NonEmpty(l1, h1), NonEmpty(l2, h2)) =>
      if !intersects(that) then Empty
      else Interval.fromBounds(Interval.tighterLow(l1, l2), Interval.tighterHigh(h1, h2))

  def union(that: Interval): List[Interval] = (this, that) match
    case (Empty, Empty)    => List(Interval.empty)
    case (Empty, other)    => List(other)
    case (other, Empty)    => List(other)
    case (NonEmpty(l1, h1), NonEmpty(l2, h2)) =>
      if intersects(that) || adjacentTo(that) then
        List(Interval.fromBounds(Interval.lowerHull(l1, l2), Interval.upperHull(h1, h2)))
      else
        List(this, that).sorted(using Interval.intervalOrdering)

  def difference(that: Interval): List[Interval] = (this, that) match
    case (Empty, _)     => List(Interval.empty)
    case (other, Empty) => List(other)
    case (NonEmpty(_, _), NonEmpty(_, _)) =>
      if !intersects(that) then List(this)
      else
        val leftPart = Interval.leftDifferencePart(this, that)
        val rightPart = Interval.rightDifferencePart(this, that)
        List(leftPart, rightPart).flatten.map(Interval.ground).filter(!_.isEmpty)

  /** Smallest single interval covering both, including any gap between them. */
  def hull(that: Interval): Interval = (this, that) match
    case (Empty, other) => other
    case (other, Empty) => other
    case (NonEmpty(l1, h1), NonEmpty(l2, h2)) =>
      Interval.fromBounds(Interval.lowerHull(l1, l2), Interval.upperHull(h1, h2))

  /** Lattice points strictly between these intervals.
   *  `None` when either side is empty, or the intervals intersect or touch.
   */
  def gap(that: Interval): Option[Interval] =
    if isEmpty || that.isEmpty || intersects(that) || adjacentTo(that) then None
    else if isStrictlyLeftOf(that) then Interval.gapBetween(this, that)
    else if that.isStrictlyLeftOf(this) then Interval.gapBetween(that, this)
    else None

  def adjacentTo(that: Interval): Boolean = Interval.areAdjacent(this, that)

  /** Points `< point` on the left, points `>= point` on the right.
   *  A side with no lattice points is [[Empty]]. The two sides partition this interval,
   *  and merging them restores the same points.
   */
  def splitBefore(point: Long): (Interval, Interval) = splitAt(point, pointOnLeft = false)

  /** Points `<= point` on the left, points `> point` on the right.
   *  A side with no lattice points is [[Empty]].
   */
  def splitAfter(point: Long): (Interval, Interval) = splitAt(point, pointOnLeft = true)

  /** Largest sub-interval whose points are `< point`. */
  def below(point: Long): Interval = splitBefore(point)._1

  /** Largest sub-interval whose points are `<= point`. */
  def atMost(point: Long): Interval = splitAfter(point)._1

  /** Largest sub-interval whose points are `>= point`. */
  def atLeast(point: Long): Interval = splitBefore(point)._2

  /** Largest sub-interval whose points are `> point`. */
  def above(point: Long): Interval = splitAfter(point)._2

  /** Strict left part, intersection, and strict right part of this interval against `that`.
   *  An empty `that` yields `Split(this, Empty, Empty)`.
   */
  def splitAround(that: Interval): Interval.Split =
    if isEmpty then Interval.Split(Empty, Empty, Empty)
    else if that.isEmpty then Interval.Split(this, Empty, Empty)
    else
      val overlap = intersection(that)
      if !intersects(that) then
        if isStrictlyLeftOf(that) then Interval.Split(this, Empty, Empty)
        else Interval.Split(Empty, Empty, this)
      else
        val left = Interval.remnant(Interval.leftDifferencePart(this, that))
        val right = Interval.remnant(Interval.rightDifferencePart(this, that))
        Interval.Split(left, overlap, right)

  /** Shifts both bounds by `delta` (open/closed kinds preserved). */
  def shift(delta: Long): Interval = this match
    case Empty => Empty
    case NonEmpty(low, high) =>
      Interval.fromBounds(
        Boundary(Math.addExact(low.value, delta), low.boundaryType),
        Boundary(Math.addExact(high.value, delta), high.boundaryType)
      )

  /** Maps each bound value `p` to `origin - p`. The kind travels with the value, so the sides swap. */
  def reflect(origin: Long): Interval = this match
    case Empty => Empty
    case NonEmpty(low, high) =>
      Interval.fromBounds(
        Boundary(Math.subtractExact(origin, high.value), high.boundaryType),
        Boundary(Math.subtractExact(origin, low.value), low.boundaryType)
      )

  /** Moves both bounds outward by `by`, preserving open/closed kinds. `by` must be non-negative. */
  def grow(by: Long): Interval =
    require(by >= 0L, s"Grow amount must be non-negative, got $by")
    this match
      case Empty => Empty
      case NonEmpty(low, high) =>
        if by == 0L then this
        else Interval.fromBounds(
          Boundary(Math.subtractExact(low.value, by), low.boundaryType),
          Boundary(Math.addExact(high.value, by), high.boundaryType)
        )

  /** Moves both bounds inward by `by`. Collapses to [[Empty]] when no lattice point remains. */
  def shrink(by: Long): Interval =
    require(by >= 0L, s"Shrink amount must be non-negative, got $by")
    this match
      case Empty => Empty
      case NonEmpty(low, high) =>
        if by == 0L then this
        else Interval.ground(Interval.fromBounds(
          Boundary(Math.addExact(low.value, by), low.boundaryType),
          Boundary(Math.subtractExact(high.value, by), high.boundaryType)
        ))

  /** Whether this interval lies entirely inside `that` (`this ⊆ that`). */
  def subsetOf(that: Interval): Boolean = (this, that) match
    case (Empty, _) => true
    case (_, Empty) => false
    case (NonEmpty(l1, h1), NonEmpty(l2, h2)) =>
      val lowCheck = if l1.value > l2.value then true else if l1.value < l2.value then false else (l1.boundaryType, l2.boundaryType) match
        case (_, BoundaryType.Closed) => true
        case (BoundaryType.Open, BoundaryType.Open) => true
        case (BoundaryType.Closed, BoundaryType.Open) => false

      val highCheck = if h1.value < h2.value then true else if h1.value > h2.value then false else (h1.boundaryType, h2.boundaryType) match
        case (_, BoundaryType.Closed) => true
        case (BoundaryType.Open, BoundaryType.Open) => true
        case (BoundaryType.Closed, BoundaryType.Open) => false

      lowCheck && highCheck

  /** Contained lattice points, low to high. Prefer [[length]] or [[lengthBig]] when the interval is huge. */
  def iterator: Iterator[Long] = Interval.latticeSpan(this) match
    case Some(low, high) => (low to high).iterator
    case None            => Iterator.empty

  /** Where `point` sits relative to this interval. [[RelativePosition.Inside]] iff [[contains]].
   *  An open endpoint is outside: `(5, 10)` is `Before` at 5 and `After` at 10.
   *  [[Empty]] has no bounds and is reported as `Before`.
   */
  def relationTo(point: Long): RelativePosition = this match
    case Empty => RelativePosition.Before
    case NonEmpty(_, _) if contains(point) => RelativePosition.Inside
    case NonEmpty(low, _) if point < low.value || (point == low.value && low.boundaryType == BoundaryType.Open) =>
      RelativePosition.Before
    case _ => RelativePosition.After

  override def toString: String = this match
    case Empty => "[]"
    case NonEmpty(low, high) =>
      val l = if low.boundaryType == BoundaryType.Open then "(" else "["
      val r = if high.boundaryType == BoundaryType.Open then ")" else "]"
      s"$l${low.value}, ${high.value}$r"

  private def isStrictlyLeftOf(that: Interval): Boolean = (this, that) match
    case (NonEmpty(_, high), NonEmpty(low, _)) =>
      high.value < low.value ||
        (high.value == low.value && (high.boundaryType == BoundaryType.Open || low.boundaryType == BoundaryType.Open))
    case _ => false

  private def splitAt(point: Long, pointOnLeft: Boolean): (Interval, Interval) = this match
    case Empty => (Empty, Empty)
    case NonEmpty(low, high) =>
      val leftCut = Boundary(point, if pointOnLeft then BoundaryType.Closed else BoundaryType.Open)
      val rightCut = Boundary(point, if pointOnLeft then BoundaryType.Open else BoundaryType.Closed)
      val left = Interval.ground(Interval.fromBounds(low, Interval.tighterHigh(high, leftCut)))
      val right = Interval.ground(Interval.fromBounds(Interval.tighterLow(low, rightCut), high))
      (left, right)

/** Unique empty interval (same style as [[mckey_lib.geometry.grid.Box.Empty]]). */
case object Empty extends Interval
case class NonEmpty private[intervals] (low: Boundary, high: Boundary) extends Interval

object Interval:
  /** Strict left part, overlap, and strict right part of [[Interval.splitAround]]. */
  final case class Split(left: Interval, overlap: Interval, right: Interval) derives CanEqual

  def closed(low: Long, high: Long): Interval = if low <= high then NonEmpty(Boundary(low, BoundaryType.Closed), Boundary(high, BoundaryType.Closed)) else Empty
  def open(low: Long, high: Long): Interval = if low < high then NonEmpty(Boundary(low, BoundaryType.Open), Boundary(high, BoundaryType.Open)) else Empty
  def leftClosed(low: Long, high: Long): Interval = if low < high then NonEmpty(Boundary(low, BoundaryType.Closed), Boundary(high, BoundaryType.Open)) else Empty
  def rightClosed(low: Long, high: Long): Interval = if low < high then NonEmpty(Boundary(low, BoundaryType.Open), Boundary(high, BoundaryType.Closed)) else Empty
  def point(value: Long): Interval = closed(value, value)
  def empty: Interval = Empty

  private[intervals] def fromBounds(low: Boundary, high: Boundary): Interval =
    if low.value < high.value then NonEmpty(low, high)
    else if low.value == high.value && low.boundaryType == BoundaryType.Closed && high.boundaryType == BoundaryType.Closed then NonEmpty(low, high)
    else Empty

  private def oppositeBoundary(boundary: Boundary): Boundary =
    val oppositeType =
      if boundary.boundaryType == BoundaryType.Open then BoundaryType.Closed
      else BoundaryType.Open
    Boundary(boundary.value, oppositeType)

  private def closedBoundary(value: Long): Boundary = Boundary(value, BoundaryType.Closed)

  /** More inclusive lower bound: the farther-left value, or closed when the values match. */
  private def lowerHull(a: Boundary, b: Boundary): Boundary =
    if a.value < b.value then a
    else if a.value > b.value then b
    else Boundary(a.value, if a.boundaryType == BoundaryType.Closed || b.boundaryType == BoundaryType.Closed then BoundaryType.Closed else BoundaryType.Open)

  /** More inclusive upper bound: the farther-right value, or closed when the values match. */
  private def upperHull(a: Boundary, b: Boundary): Boundary =
    if a.value > b.value then a
    else if a.value < b.value then b
    else Boundary(a.value, if a.boundaryType == BoundaryType.Closed || b.boundaryType == BoundaryType.Closed then BoundaryType.Closed else BoundaryType.Open)

  /** More restrictive lower bound: the farther-right value, or open when the values match. */
  private def tighterLow(a: Boundary, b: Boundary): Boundary =
    if a.value > b.value then a
    else if a.value < b.value then b
    else Boundary(a.value, if a.boundaryType == BoundaryType.Open || b.boundaryType == BoundaryType.Open then BoundaryType.Open else BoundaryType.Closed)

  /** More restrictive upper bound: the farther-left value, or open when the values match. */
  private def tighterHigh(a: Boundary, b: Boundary): Boundary =
    if a.value < b.value then a
    else if a.value > b.value then b
    else Boundary(a.value, if a.boundaryType == BoundaryType.Open || b.boundaryType == BoundaryType.Open then BoundaryType.Open else BoundaryType.Closed)

  private def latticeSpan(interval: Interval): Option[(Long, Long)] = interval match
    case Empty => None
    case NonEmpty(low, high) =>
      val start =
        if low.boundaryType == BoundaryType.Closed then low.value
        else Math.addExact(low.value, 1L)
      val end =
        if high.boundaryType == BoundaryType.Closed then high.value
        else Math.subtractExact(high.value, 1L)
      if start <= end then Some((start, end)) else None

  /** Drops a non-empty interval that contains no lattice point, such as `(1, 2)`. */
  private def ground(interval: Interval): Interval =
    if interval.isEmpty || latticeSpan(interval).isDefined then interval else Empty

  private def remnant(part: Option[Interval]): Interval =
    part.map(ground).filter(!_.isEmpty).getOrElse(Empty)

  private def gapBetween(left: Interval, right: Interval): Option[Interval] = (left, right) match
    case (NonEmpty(_, high), NonEmpty(low, _)) =>
      val between = ground(fromBounds(oppositeBoundary(high), oppositeBoundary(low)))
      if between.isEmpty then None else Some(between)
    case _ => None

  private def leftDifferencePart(source: Interval, removed: Interval): Option[Interval] = (source, removed) match
    case (NonEmpty(sourceLow, _), NonEmpty(removedLow, _)) =>
      if sourceLow.value < removedLow.value then Some(fromBounds(sourceLow, oppositeBoundary(removedLow)))
      else if sourceLow.value > removedLow.value then None
      else (sourceLow.boundaryType, removedLow.boundaryType) match
        case (BoundaryType.Closed, BoundaryType.Open) => Some(fromBounds(sourceLow, closedBoundary(sourceLow.value)))
        case _                                       => None
    case _ => None

  private def rightDifferencePart(source: Interval, removed: Interval): Option[Interval] = (source, removed) match
    case (NonEmpty(_, sourceHigh), NonEmpty(_, removedHigh)) =>
      if sourceHigh.value > removedHigh.value then Some(fromBounds(oppositeBoundary(removedHigh), sourceHigh))
      else if sourceHigh.value < removedHigh.value then None
      else (sourceHigh.boundaryType, removedHigh.boundaryType) match
        case (BoundaryType.Closed, BoundaryType.Open) => Some(fromBounds(closedBoundary(sourceHigh.value), sourceHigh))
        case _                                        => None
    case _ => None

  private def areAdjacent(i1: Interval, i2: Interval): Boolean = (i1, i2) match
    case (Empty, _) | (_, Empty) => false
    case (NonEmpty(l1, h1), NonEmpty(l2, h2)) =>
      val touch1 = h1.value == l2.value && (h1.boundaryType == BoundaryType.Closed || l2.boundaryType == BoundaryType.Closed)
      val touch2 = h2.value == l1.value && (h2.boundaryType == BoundaryType.Closed || l1.boundaryType == BoundaryType.Closed)
      val step1  = h1.value != Long.MaxValue && h1.value + 1 == l2.value && h1.boundaryType == BoundaryType.Closed && l2.boundaryType == BoundaryType.Closed
      val step2  = h2.value != Long.MaxValue && h2.value + 1 == l1.value && h2.boundaryType == BoundaryType.Closed && l1.boundaryType == BoundaryType.Closed
      touch1 || touch2 || step1 || step2

  given intervalOrdering: Ordering[Interval] with
    private def compareBoundaryType(x: BoundaryType, y: BoundaryType): Int = (x, y) match
      case (BoundaryType.Closed, BoundaryType.Open) => -1
      case (BoundaryType.Open, BoundaryType.Closed) => 1
      case _                                       => 0

    def compare(x: Interval, y: Interval): Int = (x, y) match
      case (Empty, Empty) => 0
      case (Empty, _)     => -1
      case (_, Empty)     => 1
      case (NonEmpty(l1, h1), NonEmpty(l2, h2)) =>
        val lowValue = l1.value.compare(l2.value)
        if lowValue != 0 then lowValue
        else
          val lowBoundary = compareBoundaryType(l1.boundaryType, l2.boundaryType)
          if lowBoundary != 0 then lowBoundary
          else
            val highValue = h1.value.compare(h2.value)
            if highValue != 0 then highValue
            else compareBoundaryType(h1.boundaryType, h2.boundaryType)
