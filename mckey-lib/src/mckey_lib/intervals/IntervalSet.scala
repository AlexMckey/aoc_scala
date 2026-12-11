package mckey_lib.intervals

import scala.annotation.tailrec

case class IntervalSet private (private val intervals: List[Interval]) derives CanEqual:
  def isEmpty: Boolean = intervals.isEmpty
  def nonEmpty: Boolean = intervals.nonEmpty
  def size: Int = intervals.length
  def length: Long = intervals.foldLeft(0L)((total, interval) => Math.addExact(total, interval.length))
  def lengthBig: BigInt = intervals.foldLeft(BigInt(0))((total, interval) => total + interval.lengthBig)
  def contains(point: Long): Boolean = intervals.exists(_.contains(point))

  /** The normalized component that contains `point`, if any. */
  def componentAt(point: Long): Option[Interval] =
    @tailrec
    def loop(rem: List[Interval]): Option[Interval] = rem match
      case Nil => None
      case head :: tail =>
        head.relationTo(point) match
          case RelativePosition.Inside => Some(head)
          case RelativePosition.After => loop(tail)
          case RelativePosition.Before => None

    loop(intervals)

  def add(interval: Interval): IntervalSet =
    if interval.isEmpty then this else IntervalSet.merge(interval :: intervals)

  def remove(interval: Interval): IntervalSet =
    if interval.isEmpty then this else IntervalSet.fromList(intervals.flatMap(_.difference(interval)))

  def intersects(that: IntervalSet): Boolean =
    intervals.exists(i => that.intervals.exists(i.intersects))

  def intersection(that: IntervalSet): IntervalSet =
    val res = for i <- intervals; j <- that.intervals; inter = i.intersection(j) if !inter.isEmpty yield inter
    IntervalSet.fromList(res)

  def union(that: IntervalSet): IntervalSet = IntervalSet.merge(intervals ++ that.intervals)

  def difference(that: IntervalSet): IntervalSet =
    if that.isEmpty then this
    else
      val res = intervals.foldLeft(List.empty[Interval]) { (acc, i) =>
        val remaining = that.intervals.foldLeft(List(i)) { (curr, r) => curr.flatMap(_.difference(r)) }
        acc ++ remaining
      }
      IntervalSet.fromList(res)

  def +(interval: Interval): IntervalSet = add(interval)
  def -(interval: Interval): IntervalSet = remove(interval)
  def ++(that: IntervalSet): IntervalSet = union(that)
  def ∩(that: IntervalSet): IntervalSet  = intersection(that)
  def \(that: IntervalSet): IntervalSet  = difference(that)

  /** Shifts every interval by `delta`. */
  def shift(delta: Long): IntervalSet =
    if delta == 0L then this
    else IntervalSet.fromList(intervals.map(_.shift(delta)))

  /** Maps every bound `p` to `origin - p`. Components come back in ascending order. */
  def reflect(origin: Long): IntervalSet =
    IntervalSet.fromList(intervals.map(_.reflect(origin)))

  /** Points `< point` on the left, points `>= point` on the right. */
  def splitBefore(point: Long): (IntervalSet, IntervalSet) = splitEach(_.splitBefore(point))

  /** Points `<= point` on the left, points `> point` on the right. */
  def splitAfter(point: Long): (IntervalSet, IntervalSet) = splitEach(_.splitAfter(point))

  /** Components restricted to points `< point`. */
  def below(point: Long): IntervalSet = splitBefore(point)._1

  /** Components restricted to points `<= point`. */
  def atMost(point: Long): IntervalSet = splitAfter(point)._1

  /** Components restricted to points `>= point`. */
  def atLeast(point: Long): IntervalSet = splitBefore(point)._2

  /** Components restricted to points `> point`. */
  def above(point: Long): IntervalSet = splitAfter(point)._2

  /** Gaps between successive components. The exterior outside [[span]] is not included. */
  def holes: IntervalSet =
    val gaps = intervals.zip(intervals.tail).flatMap { (left, right) => left.gap(right) }
    IntervalSet.fromList(gaps)

  /** `universe` with this set removed. An empty universe yields an empty set. */
  def complement(universe: Interval): IntervalSet =
    if universe.isEmpty then IntervalSet.empty
    else if isEmpty then IntervalSet.single(universe)
    else intervals.foldLeft(IntervalSet.single(universe))((acc, interval) => acc.remove(interval))

  /** Smallest interval covering every component, including holes. `None` when this set is empty. */
  def span: Option[Interval] =
    if isEmpty then None
    else (intervals.head, intervals.last) match
      case (NonEmpty(low, _), NonEmpty(_, high)) => Some(NonEmpty(low, high))
      case _ => None

  def toList: List[Interval] = intervals
  def toVector: Vector[Interval] = intervals.toVector
  def iterator: Iterator[Interval] = intervals.iterator
  override def toString: String = if isEmpty then "{}" else intervals.mkString("{", ", ", "}")

  private def splitEach(split: Interval => (Interval, Interval)): (IntervalSet, IntervalSet) =
    val (lefts, rights) = intervals.map(split).unzip
    (IntervalSet.fromList(lefts), IntervalSet.fromList(rights))

object IntervalSet:
  val empty: IntervalSet = IntervalSet(List.empty)

  def single(interval: Interval): IntervalSet = if interval.isEmpty then empty else IntervalSet(List(interval))
  def fromList(intervals: List[Interval]): IntervalSet = merge(intervals)
  def fromRanges(ranges: (Long, Long)*): IntervalSet = fromList(ranges.map(Interval.closed).toList)

  def merge(intervals: List[Interval]): IntervalSet =
    val filtered = intervals.filter(!_.isEmpty)
    if filtered.isEmpty then empty
    else
      val sorted = filtered.sorted(using Interval.intervalOrdering)

      @tailrec
      def loop(rem: List[Interval], acc: List[Interval]): List[Interval] = rem match
        case Nil => acc.reverse
        case curr :: tail => acc match
          case Nil => loop(tail, List(curr))
          case last :: rest =>
            val merged = last.union(curr)
            if merged.size == 1 then loop(tail, merged.head :: rest)
            else loop(tail, curr :: acc)

      IntervalSet(loop(sorted, List.empty))

  def complement(set: IntervalSet, universe: Interval): IntervalSet = set.complement(universe)

  def span(set: IntervalSet): Option[Interval] = set.span

  def apply(intervals: Interval*): IntervalSet = fromList(intervals.toList)
