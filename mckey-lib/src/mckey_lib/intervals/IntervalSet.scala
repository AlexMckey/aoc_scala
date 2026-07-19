package mckey_lib.intervals

import scala.annotation.tailrec

case class IntervalSet private (private val intervals: List[Interval]) derives CanEqual:
  def isEmpty: Boolean = intervals.isEmpty
  def nonEmpty: Boolean = intervals.nonEmpty
  def size: Int = intervals.length
  def length: Long = intervals.foldLeft(0L)((total, interval) => Math.addExact(total, interval.length))
  def contains(point: Long): Boolean = intervals.exists(_.contains(point))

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

  def toList: List[Interval] = intervals
  def toVector: Vector[Interval] = intervals.toVector
  def iterator: Iterator[Interval] = intervals.iterator
  override def toString: String = if isEmpty then "∅" else intervals.mkString("{", ", ", "}")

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

  def complement(set: IntervalSet, universe: Interval): IntervalSet =
    if universe.isEmpty then empty
    else if set.isEmpty then single(universe)
    else set.intervals.foldLeft(single(universe))((acc, i) => acc.difference(single(i)))

  def span(set: IntervalSet): Option[Interval] =
    if set.isEmpty then None
    else (set.intervals.head, set.intervals.last) match
      case (NonEmpty(l, _), NonEmpty(_, h)) => Some(NonEmpty(l, h))
      case _ => None

  def apply(intervals: Interval*): IntervalSet = fromList(intervals.toList)
