package mckey_lib.intervals

enum BoundaryType derives CanEqual:
  case Open, Closed

case class Boundary(value: Long, boundaryType: BoundaryType)

sealed trait Interval derives CanEqual:
  def isEmpty: Boolean = this match
    case Empty => true
    case _     => false

  def contains(point: Long): Boolean = this match
    case Empty => false
    case NonEmpty(low, high) =>
      val lowCheck = if low.boundaryType == BoundaryType.Open then point > low.value else point >= low.value
      val highCheck = if high.boundaryType == BoundaryType.Open then point < high.value else point <= high.value
      lowCheck && highCheck

  def length: Long = this match
    case Empty => 0L
    case NonEmpty(low, high) =>
      val base = Math.subtractExact(high.value, low.value)
      val modifier = (low.boundaryType, high.boundaryType) match
        case (BoundaryType.Open, BoundaryType.Open)     => -1L
        case (BoundaryType.Closed, BoundaryType.Closed) => 1L
        case _                                          => 0L
      Math.addExact(base, modifier)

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
      else
        val newLow =
          if l1.value > l2.value then l1
          else if l1.value < l2.value then l2
          else Boundary(l1.value, if l1.boundaryType == BoundaryType.Open || l2.boundaryType == BoundaryType.Open then BoundaryType.Open else BoundaryType.Closed)

        val newHigh =
          if h1.value < h2.value then h1
          else if h1.value > h2.value then h2
          else Boundary(h1.value, if h1.boundaryType == BoundaryType.Open || h2.boundaryType == BoundaryType.Open then BoundaryType.Open else BoundaryType.Closed)

        Interval.fromBounds(newLow, newHigh)

  def union(that: Interval): List[Interval] = (this, that) match
    case (Empty, Empty)    => List(Interval.empty)
    case (Empty, other)    => List(other)
    case (other, Empty)    => List(other)
    case (NonEmpty(l1, h1), NonEmpty(l2, h2)) =>
      if intersects(that) || Interval.areAdjacent(this, that) then
        val newLow =
          if l1.value < l2.value then l1
          else if l1.value > l2.value then l2
          else Boundary(l1.value, if l1.boundaryType == BoundaryType.Closed || l2.boundaryType == BoundaryType.Closed then BoundaryType.Closed else BoundaryType.Open)

        val newHigh =
          if h1.value > h2.value then h1
          else if h1.value < h2.value then h2
          else Boundary(h1.value, if h1.boundaryType == BoundaryType.Closed || h2.boundaryType == BoundaryType.Closed then BoundaryType.Closed else BoundaryType.Open)

        List(Interval.fromBounds(newLow, newHigh))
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
        List(leftPart, rightPart).flatten.filter(!_.isEmpty)

  /** Shifts both bounds by `delta` (open/closed kinds preserved). */
  def shift(delta: Long): Interval = this match
    case Empty => Empty
    case NonEmpty(low, high) =>
      Interval.fromBounds(
        Boundary(Math.addExact(low.value, delta), low.boundaryType),
        Boundary(Math.addExact(high.value, delta), high.boundaryType)
      )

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

  override def toString: String = this match
    case Empty => "∅"
    case NonEmpty(low, high) =>
      val l = if low.boundaryType == BoundaryType.Open then "(" else "["
      val r = if high.boundaryType == BoundaryType.Open then ")" else "]"
      s"$l${low.value}, ${high.value}$r"

/** Unique empty interval (same style as [[mckey_lib.geometry.grid.Box.Empty]]). */
case object Empty extends Interval
case class NonEmpty private[intervals] (low: Boundary, high: Boundary) extends Interval

object Interval:
  def closed(low: Long, high: Long): Interval = if low <= high then NonEmpty(Boundary(low, BoundaryType.Closed), Boundary(high, BoundaryType.Closed)) else Empty
  def open(low: Long, high: Long): Interval = if low < high then NonEmpty(Boundary(low, BoundaryType.Open), Boundary(high, BoundaryType.Open)) else Empty
  def leftClosed(low: Long, high: Long): Interval = if low < high then NonEmpty(Boundary(low, BoundaryType.Closed), Boundary(high, BoundaryType.Open)) else Empty
  def rightClosed(low: Long, high: Long): Interval = if low < high then NonEmpty(Boundary(low, BoundaryType.Open), Boundary(high, BoundaryType.Closed)) else Empty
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

  private[intervals] def areAdjacent(i1: Interval, i2: Interval): Boolean = (i1, i2) match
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
